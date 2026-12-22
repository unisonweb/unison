{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | MCode to LLVM IR, for the subset the JIT supports. See design.md for
-- the conventions ("Code generation" for how this module is organized).
--
-- Within a function, every Unison stack slot is an LLVM alloca: @%u<k>@
-- holds the unboxed word and @%b<k>@ the boxed pointer of the slot at
-- frame offset @k@, which is stack index @fp + k@. The frame depth
-- @d@ (the interpreter's @sp - fp@) is known statically at every point, so
-- MCode's "slot @i@ from the top" is frame offset @d - i@. The real stack
-- is touched only at entry, before a tail call, and on exit paths.
--
-- The generator is strict throughout (see "Unison.Runtime.JIT.Strict"):
-- its text is 'Text', its sequences are 'Deque's, its pairs are 'Pair's,
-- and every field of its state is strict, so nothing it builds is a thunk.
module Unison.Runtime.JIT.Codegen
  ( Env (..),
    Cells (..),
    CtxOffsets (..),
    RtsFacts (..),
    Function (..),
    Deferred (..),
    AuxKey,
    AuxMemo,
    genFunction,
    genDeferred,
    modulePrelude,
    boxHelperText,
    patchIndices,
    relocateCells,
    countingCell,
    pushCount,
    startsSupported,
    callOutWorthwhile,
    instrNative,
    instrNativeIn,
    Switches (..),
    switches,
    unitForeign,
    emptyArrayForeign,
    workerShape,
    workerArityOk,
    staticWidth,
    mayYieldWitness,
    Worker (..),
  )
where

import Control.Monad (foldM, foldM_, forM, forM_, unless, void, when)
import Control.Monad.State.Strict hiding (put)
import Control.Monad.State.Strict qualified as State
import Data.Bits (shiftL, shiftR)
import Data.Char (ord)
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Primitive.PrimArray (primArrayToList)
import Data.Text qualified as UText
import Data.Vector qualified as V
import Data.Word (Word64)
import Foreign.Ptr (Ptr, WordPtr (..), minusPtr, nullPtr, plusPtr, ptrToWordPtr)
import GHC.Float (castDoubleToWord64)
import System.Info (arch, os)
import Unison.Reference (Reference)
import Unison.Runtime.ANF (PackedTag (..))
import Unison.Runtime.Builtin.Decls qualified as Ty (unitRef)
import Unison.Runtime.Foreign.Function.Type (ForeignFunc (..))
import Unison.Runtime.JIT.Config (Config, disabled, exitCall)
import Unison.Runtime.JIT.Exits (Exit (..))
import Unison.Runtime.JIT.Frames (Frame (..))
import Unison.Runtime.JIT.Layout
import Unison.Runtime.JIT.Loops (loopCon, loopConArity)
import Unison.Runtime.JIT.Pool
import Unison.Runtime.JIT.Strict
import Unison.Runtime.MCode hiding (Env)
import Unison.Runtime.MCode qualified as MCode (GRef (Env))
import Unison.Runtime.MCode.Live (instrReads, (<+>))
import Unison.Runtime.MCode.Live qualified as Live
import Unison.Runtime.Stack (MCombs, MRef, MSection, Val (..))
import Unison.Runtime.TypeTags qualified as TT
import Unison.Runtime.Wide (wideK, wideOn, wideWidth)
import Unison.Util.Deque (Deque, (<|), (><), (|>), pattern Empty, pattern (:<|))
import Unison.Util.Deque qualified as D
import Unison.Util.EnumContainers qualified as EC
import Unison.Util.Text qualified as UT

-- | Byte offsets of the fields of the C @Ctx@, from @unison_jit_ctx_layout@.
data CtxOffsets = CtxOffsets
  { oUstk, oBstk, oPool, oStackSize, oHplim, oAp, oFp, oSp, oMaxSp, oMinSp, oStressPoll, oStressPollLeft, oStressCallee, oStressCalleeLeft, oFrames, oNFrames, oMaxFrames, oCStackLimit, oCap, oBudgetEnd, oHp, oHpLim, oHenv, oNLocals, oNmBarrier, oWArgs :: !Int
  }

-- | From unison_jit_rts_facts: the info pointers and layouts of the two
-- arrays a @Seg@ is made of.
data RtsFacts = RtsFacts
  { rArrWordsInfo, rArrPtrsInfo :: !Int,
    -- | ByteArray#: header words including the byte count, and the word index of the count
    rBytesHeader, rBytesCount :: !Int,
    -- | Array#: header words, word index of the element count and of the payload size
    rPtrsHeader, rPtrsCount, rPtrsSize :: !Int,
    -- | log2 of elements per card-table byte
    rCardBits :: !Int,
    -- | word index of a MutVar#'s content
    rMutVarVar :: !Int,
    -- | info pointer a mutable Array# gets when written
    rArrPtrsDirtyInfo :: !Int,
    -- | the process runs the non-moving collector (+RTS -xn): pointer
    -- stores into the boxed stack and into arrays get its write barrier
    -- ('pushOld'); nothing is generated for it otherwise
    rNonmoving :: !Bool
  }

data Env = Env
  { envLayouts :: !Layouts,
    envCtx :: !CtxOffsets,
    -- | emit the stress-mode poll countdown
    envStressPoll :: !Bool,
    -- | emit the stress-mode "callee not compiled" countdown
    envStressCallee :: !Bool,
    -- | exits write the frame back through a call (see 'joinCall')
    envExitCall :: !Bool,
    -- | the stores of those calls' arguments are shared between a
    -- function's sites (see 'joinChain')
    envExitChain :: !Bool,
    -- | the group being compiled, for the arity of Let body combinators
    envCombs :: !MCombs,
    -- | pool index of every constant this group uses
    envPool :: !(Map.Map PoolKey Int),
    envRts :: !RtsFacts,
    -- | the number each type reference has in the process
    -- (Unison.Runtime.TypeNumbers: the type part of a packed tag), for the one match arm that compares a whole tag (a
    -- lone wide constructor's; no other declaration of a type is needed:
    -- field counts come from the arms and the objects, 'genDMatchClosure')
    envTypeNumbers :: !(Map.Map Reference Word64),
    -- | cells for the auxiliary functions (re-entry points), taken in order
    envCells :: !Cells,
    -- | features turned off for debugging (see Config)
    envDisabled :: !(Deque Text),
    -- | leave the re-entry points that are only used when something exits
    -- (bodies of Lets inside bindings, slow paths of instructions with a
    -- native fast path) to be generated when they turn out to be used:
    -- each gets a cell and a 'Deferred', but no code
    envLazy :: !Bool,
    -- | the auxiliary functions already known for the function this one
    -- belongs to, generated or deferred: a re-entry function generated
    -- later reuses the cells its parent handed out
    envKnown :: !AuxMemo,
    -- | the functions defined in the module being generated, by cell: a
    -- call to one of them is a direct call to its symbol, which LLVM can
    -- inline, instead of a call through the cell
    envLocal :: !(Map.Map (Ptr NativeCell) Text),
    -- | the functions of this module that have a worker (see 'feWorker'),
    -- by cell
    envWorkers :: !(Map.Map (Ptr NativeCell) Worker),
    -- | the code is from a sandboxed code cache: Ref.cas and
    -- Ref.readForCas are left to the interpreter, which refuses them
    envSandboxed :: !Bool,
    -- | the function's own symbol gets internal linkage: it is a private
    -- copy of a callee (see Compile's 'uCopy'), which LLVM drops once it
    -- is inlined at every call. Its worker is internal already; its
    -- auxiliary functions stay external, since they are installed in cells
    envInternal :: !Bool,
    -- | what the settings turn on in the generator (see 'switches')
    envSwitches :: !Switches,
    -- | the size of the constant pool's first array (see Pool): a function
    -- that uses only indices below it never checks the array it was given
    envPoolStable :: !Int
  }

-- | The cells left for auxiliary functions: a supply without end (the
-- first pass over a module, which only counts what each function needs),
-- or what remains of the module's block.
-- | A function of the module that has a worker: the worker's symbol, its
-- arity, and whether it is narrow (returns one result pair where the
-- convention has 'resultWidth': a function whose code cannot yield a
-- witness, 'mayYieldWitness', needs no field pairs, and the seven-word
-- return was the cost of every call that LLVM did not inline).
data Worker = Worker
  { wName :: !Text,
    wArity :: !Int,
    wNarrow :: !Bool,
    -- | a product-return worker (Unison.Runtime.MCode.Explode): it
    -- returns this many pairs, the leaves of the product, whoever calls
    -- it; it has no register entry, and only its module's lets of that
    -- many names and its wrapper call it
    wStatic :: !(Maybe Int)
  }

-- | The cells for a function's auxiliary functions: counted while the
-- function is generated (each gets a placeholder, 'countingCell', that
-- 'relocateCells' replaces once a block of real cells is allocated), or
-- given.
data Cells = Counting !Int | Cells !(Deque (Ptr NativeCell))

-- | The next cell, if there is one.
takeCell :: Cells -> Maybe (Pair (Ptr NativeCell) Cells)
takeCell = \case
  Counting k -> Just (Pair (countingCell k) (Counting (k + 1)))
  Cells (c :<| cs) -> Just (Pair c (Cells cs))
  Cells _ -> Nothing

-- | The placeholder for the @k@th auxiliary cell of a function: a small
-- address no real cell can have.
countingCell :: Int -> Ptr NativeCell
countingCell k = nullPtr `plusPtr` (k + 1)

-- | Replaces the placeholder cells in what a function's generation
-- produced by the real ones, @real k@ for the @k@th.
relocateCells :: (Int -> Ptr NativeCell) -> Function -> Function
relocateCells real f =
  f
    { fnExits = fmap exit (fnExits f),
      fnFrames = fmap (\(Frame cix n body c) -> Frame cix n body (cell c)) (fnFrames f),
      fnAux = fmap (\(Pair sym c) -> Pair sym (cell c)) (fnAux f),
      fnDeferred = fmap (\d -> d {dCell = cell (dCell d)}) (fnDeferred f),
      fnMemo = fmap (\(Pair sym c) -> Pair sym (cell c)) (fnMemo f)
    }
  where
    cell c
      | c /= nullPtr, c < countingCell 1000000 = real (c `minusPtr` countingCell 0)
      | otherwise = c
    exit = \case
      GrowStack n c -> GrowStack n (cell c)
      Reenter c -> Reenter (cell c)
      Retry c cix sect -> Retry (cell c) cix sect
      CallOut cix i rest n c -> CallOut cix i rest n (cell c)
      Named name e -> Named name (exit e)
      e -> e

-- | The text of an exit or frame index in a function's IR: a placeholder
-- for the index within the function, which 'patchIndices' replaces by the
-- global one once the module's tables are registered. So one generation
-- produces both the text and the counts the tables are sized from, and
-- the two cannot disagree.
exitRef, frameRef :: Int -> Text
exitRef n = "{{E" <> tshow n <> "}}"
frameRef n = "{{F" <> tshow n <> "}}"

-- | Replaces the placeholders of 'exitRef' and 'frameRef' in a function's
-- text by the global indices, given the function's first exit and frame.
patchIndices :: Int -> Int -> UText.Text -> UText.Text
patchIndices ebase fbase = go
  where
    go t = case UText.breakOn "{{" t of
      (before, rest)
        | UText.null rest -> before
        | otherwise ->
            let kind = UText.index rest 2
                (num, after) = UText.breakOn "}}" (UText.drop 3 rest)
                n = read (UText.unpack num) :: Int
                base = if kind == 'E' then ebase else fbase
             in before <> UText.pack (show (base + n)) <> go (UText.drop 2 after)

-- | What an auxiliary function is generated from: the section (without its
-- combinator references, which have no Ord; their CombIx stays), the depth
-- it starts at, and the frame base.
type AuxKey = (GSection (), Int, Int)

type AuxMemo = Map.Map AuxKey (Pair Text (Ptr NativeCell))

-- | A re-entry function that was given a cell but not generated: all that
-- 'genDeferred' needs to generate it later.
data Deferred = Deferred
  { dName :: !Text,
    dCix :: !CombIx,
    -- | slots on the stack at entry
    dLoaded :: !Int,
    dFrameSize :: !Int,
    -- | the frame base (see 'feBase')
    dBase :: !Int,
    dBody :: !MSection,
    dCell :: !(Ptr NativeCell)
  }

data Function = Function
  { fnName :: !Text,
    -- | the LLVM text of the function and what comes with it (a module's
    -- IR can run to tens of megabytes)
    fnIR :: !Text,
    -- | in index order, starting at the module's base plus the count before this function
    fnExits :: !(Deque Exit),
    -- | likewise for the frame table
    fnFrames :: !(Deque Frame),
    fnCell :: !(Ptr NativeCell),
    -- | the symbol of the register entry, when the function has a worker
    -- (see 'genRegisterEntry')
    fnRegisterEntry :: !(Maybe Text),
    -- | the auxiliary functions defined alongside (re-entry points after
    -- call-outs, bodies of Lets inside bindings) and their cells
    fnAux :: !(Deque (Pair Text (Ptr NativeCell))),
    -- | the re-entry functions given a cell but left for later
    fnDeferred :: !(Deque Deferred),
    -- | every auxiliary function known after this one was generated
    fnMemo :: !AuxMemo,
    -- | why parts of the function fell back to the interpreter
    fnNotes :: !(Deque Text)
  }

-- | Declarations every module needs.
modulePrelude :: Text
modulePrelude =
  unlinesT . D.fromList $
    [ "declare ptr @llvm.stacksave.p0()",
      -- floats: the libm functions compiled Haskell calls for the same operations,
      -- and the intrinsics for what it does with instructions (see genPrim1)
      "declare double @exp(double)",
      "declare double @log(double)",
      "declare double @pow(double, double)",
      "declare double @cos(double)",
      "declare double @sin(double)",
      "declare double @tan(double)",
      "declare double @cosh(double)",
      "declare double @sinh(double)",
      "declare double @tanh(double)",
      "declare double @acos(double)",
      "declare double @asin(double)",
      "declare double @atan(double)",
      "declare double @asinh(double)",
      "declare double @acosh(double)",
      "declare double @atanh(double)",
      "declare double @llvm.fabs.f64(double)",
      "declare double @llvm.sqrt.f64(double)",
      "declare double @llvm.ceil.f64(double)",
      "declare double @llvm.floor.f64(double)",
      "declare double @llvm.rint.f64(double)",
      "declare i64 @llvm.fptosi.sat.i64.f64(double)",
      "declare i64 @unison_jit_pow(i64, i64)",
      "declare double @unison_jit_atan2(double, double)",
      -- arrays and refs (see "Arrays and Refs" in jit_rt.c); the pair is (ok, value)
      "declare i64 @unison_jit_barray_copy(ptr, i64, ptr, i64, i64, i64)",
      "declare ptr @unison_jit_barray_freeze(ptr, ptr, i64, i64, i64)",
      "declare ptr @unison_jit_barray_to_bytes(ptr, ptr, i64, i64)",
      "declare ptr @unison_jit_barray_from_bytes(ptr, ptr)",
      "declare ptr @unison_jit_barray_new(ptr, i64, i64, i64)",
      "declare ptr @unison_jit_barray_contents(ptr, ptr)",
      "declare ptr @unison_jit_parray_new(ptr, i64, i64, i64, ptr)",
      "declare i64 @unison_jit_parray_copy(ptr, i64, ptr, i64, i64, i64)",
      "declare i64 @unison_jit_f16_widen(i64)",
      "declare i64 @unison_jit_f16_narrow(i64)",
      "declare ptr @unison_jit_parray_freeze(ptr, ptr, i64, i64, i64)",
      "declare ptr @unison_jit_ref_new(ptr, i64, ptr)",
      "declare ptr @unison_jit_ref_read_for_cas(ptr, ptr)",
      "declare i64 @unison_jit_ref_cas(ptr, ptr, ptr, i64, ptr)",
      "declare { i64, i64 } @unison_jit_murmur(i64, ptr)",
      "declare { i64, i64 } @unison_jit_ueq(i64, ptr, i64, ptr, i64)",
      "declare { i64, i64 } @unison_jit_ucmp(i64, ptr, i64, ptr, i64)",
      "declare ptr @unison_jit_resolve_dyn(ptr, i64)",
      "declare i64 @unison_jit_rec_pos(ptr, i64)",
      "declare ptr @unison_jit_rec_set(ptr, ptr, i64, i64, ptr)",
      "declare i64 @unison_jit_set_aff(ptr, ptr, ptr)",
      "declare ptr @unison_jit_local_env(ptr, ptr)",
      "declare ptr @unison_jit_wrap_ptr(ptr, i64)",
      "declare ptr @unison_jit_alloc_words(ptr, i64)",
      "declare preserve_mostcc void @unison_jit_exit_frame(ptr, ptr, i64, i64, ptr)",
      "declare void @unison_jit_write_mutvar(ptr, ptr, ptr)",
      "declare void @unison_jit_push_old(ptr, ptr)",
      "declare void @unison_jit_exit_fail()",
      "declare i64 @unison_jit_list_size(ptr)",
      "declare ptr @unison_jit_list_view(ptr, ptr, ptr, i64, i64)",
      "declare ptr @unison_jit_list_push(ptr, ptr, i64, ptr, i64)",
      "declare ptr @unison_jit_list_index(ptr, ptr, i64, ptr, i64)",
      "declare ptr @unison_jit_list_lit(ptr, ptr, i64, ptr)",
      "declare ptr @unison_jit_list_wrap(ptr, ptr)",
      "declare ptr @unison_jit_list_cut(ptr, ptr, i64, i64)",
      "declare ptr @unison_jit_list_split(ptr, ptr, i64, ptr, i64, i64)",
      "declare ptr @unison_jit_list_append(ptr, ptr, ptr)",
      "declare i64 @unison_jit_text_size(ptr)",
      "declare ptr @unison_jit_text_append(ptr, ptr, ptr)",
      "declare ptr @unison_jit_text_cut(ptr, ptr, i64, i64)",
      "declare i64 @unison_jit_text_eq(ptr, ptr)",
      "declare i64 @unison_jit_bytes_size(ptr)",
      "declare ptr @unison_jit_bytes_append(ptr, ptr, ptr)",
      "declare ptr @unison_jit_bytes_cut(ptr, ptr, i64, i64)",
      "declare i64 @unison_jit_foreign_eq(ptr, ptr, i64)",
      "declare ptr @unison_jit_bytes_index(ptr, ptr, i64, ptr, i64, ptr)",
      "declare ptr @unison_jit_bytes_flatten(ptr, ptr)",
      "declare ptr @unison_jit_text_uncons(ptr, ptr, ptr, i64, i64, ptr, ptr, i64)",
      "declare ptr @unison_jit_int_to_text(ptr, i64, i64)",
      "declare ptr @unison_jit_float_to_text(ptr, i64)",
      "declare ptr @unison_jit_text_to_num(ptr, ptr, ptr, i64, ptr, i64)",
      "declare ptr @unison_jit_text_pack(ptr, ptr, ptr)",
      "declare ptr @unison_jit_bytes_pack(ptr, ptr, ptr)",
      "declare ptr @unison_jit_text_unpack(ptr, ptr, ptr)",
      "declare ptr @unison_jit_bytes_unpack(ptr, ptr, ptr)",
      "declare ptr @unison_jit_text_index_of(ptr, ptr, ptr, ptr, i64, ptr)",
      "declare ptr @unison_jit_bytes_index_of(ptr, ptr, ptr, ptr, i64, ptr)",
      "declare i64 @unison_jit_text_cmp(ptr, ptr)",
      "declare i64 @unison_jit_foreign_cmp(ptr, ptr, i64)",
      "declare ptr @unison_jit_char_to_text(ptr, i64)",
      "declare ptr @unison_jit_text_repeat(ptr, i64, ptr)",
      "declare ptr @unison_jit_loop_node(ptr, i64, ptr, i64, ptr, i64, ptr, i64, ptr, i64, ptr, i64)",
      "declare ptr @unison_jit_text_reverse(ptr, ptr)",
      "declare ptr @unison_jit_text_case(ptr, ptr, i64)",
      "declare ptr @unison_jit_text_to_utf8(ptr, ptr)",
      "declare ptr @unison_jit_text_from_utf8(ptr, ptr, ptr, i64)",
      "declare ptr @unison_jit_bytes_decode_nat(ptr, ptr, i64, i64, ptr, i64, i64, ptr, ptr)",
      "declare ptr @unison_jit_bytes_encode_nat(ptr, i64, i64, i64)",
      "declare i64 @unison_jit_bytes_read_ok(ptr, i64, i64)",
      "declare i64 @unison_jit_bytes_read_at(ptr, i64, i64, i64)",
      "declare ptr @unison_jit_bytes_to_base(ptr, ptr, i64)",
      "declare ptr @unison_jit_bytes_from_base(ptr, ptr, i64, ptr, i64)",
      "declare ptr @unison_jit_name(ptr, ptr, i64, i64)",
      "declare i64 @llvm.ctlz.i64(i64, i1)",
      "declare i64 @llvm.cttz.i64(i64, i1)",
      "declare i64 @llvm.ctpop.i64(i64)",
      "declare i64 @llvm.bswap.i64(i64)",
      -- branch weights: the first target is the cold one, or the hot one
      "!0 = !{!\"branch_weights\", i32 1, i32 4000}",
      "!1 = !{!\"branch_weights\", i32 4000, i32 1}"
    ]

-- | Marks a conditional branch whose first target is rarely taken (an
-- exit, a slow path), or nearly always. Without these the register
-- allocator keeps what the exit paths need in callee-saved registers, and
-- every call of the function pays to save and restore them.
unlikely, likely :: Text
unlikely = ", !prof !0"
likely = ", !prof !1"

-- ---------------------------------------------------------------------------
-- The generator

-- The state is strict in every field, and what the fields hold is strict
-- too (a 'Text', a 'Deque', a 'Pair', a strict map), so 'modify'' and 'put'
-- leave nothing unevaluated behind.
data GS = GS
  { gsFresh :: !Int,
    -- | finished blocks, in order: label and instructions
    gsBlocks :: !(Deque (Pair Text (Deque Text))),
    -- | the block being written: label and instructions
    gsCur :: !(Pair Text (Deque Text)),
    -- | exits, in order
    gsExits :: !(Deque Exit),
    gsNExits :: !Int,
    -- | frames, in order
    gsFrames :: !(Deque Frame),
    gsNFrames :: !Int,
    -- | highest frame offset used
    gsMaxK :: !Int,
    -- | slots whose value is a boolean held as an i1 register, with no
    -- closure built yet (design.md, "Slots"). Absent means the slot's
    -- allocas hold the value. Saved and restored around branch arms.
    gsKinds :: !(IM.IntMap Text),
    -- | slots holding a call's result that cannot be a witness (the callee
    -- never yields one, 'mayYieldWitness'): a Box of one is nothing and a
    -- match on one needs no witness arm. Scoped like 'gsKinds'.
    gsPlain :: !IS.IntSet,
    -- | whether the witness closures are needed, and so loaded at entry
    gsUsesWitness :: !Bool,
    -- | set when the function can't be compiled after all
    gsFailed :: !(Maybe Text),
    -- | the instruction being generated, for the message of a failure
    gsWhere :: !Text,
    -- | auxiliary functions generated so far: their IR, their names and
    -- cells, how many there are, and the cells left to hand out
    gsAuxText :: !(Deque Text),
    gsAuxCells :: !(Deque (Pair Text (Ptr NativeCell))),
    gsNAux :: !Int,
    gsCells :: !Cells,
    -- | why parts of the function fell back to the interpreter, for the log
    gsNotes :: !(Deque Text),
    -- | the captured segment of the closure being called: its arrays and
    -- element count, from 'closureCallee' for 'copyCaptured'
    gsCaptured :: !(Maybe Captured),
    -- | auxiliary functions already generated, by what they were generated
    -- from (section, depth, frame base). The same Let body or call-out
    -- continuation is met again wherever its enclosing code is generated
    -- more than once (inline after a binding and in an auxiliary function
    -- for the binding's body); without this the output grows exponentially
    -- with the nesting of bindings.
    -- The combinator references are dropped from the key (their CombIx
    -- stays), since they have no Ord.
    gsAuxMemo :: !AuxMemo,
    -- | highest pool index the function being generated uses
    gsMaxPool :: !Int,
    -- | the most words any exit site of the function being generated
    -- passes to the write-back routine (its argument block, 'joinCall')
    gsMaxExitArgs :: !Int,
    -- | re-entry functions left for later, in order
    gsDeferred :: !(Deque Deferred),
    -- | set when the function was being generated as a worker and turned
    -- out to return other than one value somewhere; it has to be
    -- generated in the uniform form instead (not undone by 'attempt')
    gsNotWorker :: !Bool,
    -- | the function being generated is a worker: it doesn't load the
    -- addresses of the Unison stacks at entry (it only needs them where
    -- it exits), so each use loads them from @Ctx@
    gsWorker :: !Bool,
    -- | the shared write-back blocks of the function being generated
    -- (see 'joinShared'), by what they write; generated at the end
    gsShared :: !(Map.Map SharedKey Shared),
    -- | the exit descriptors of the function being generated (see
    -- 'joinCall'): the global's name by its contents, and the globals
    gsDescs :: !(Map.Map Text Text),
    gsDescText :: !(Deque Text),
    -- | the blocks of the function being generated that store a slot into
    -- the exit routine's argument block (see 'joinChain'): the number of
    -- the block for a slot and the block it branches to (0 is the block
    -- that makes the call); generated at the end
    gsChain :: !(Map.Map (Pair Int Int) Int)
  }

-- | What a write-back block does, which is all that exits and unwinds
-- differ in besides the status they return: the depth (an exit records
-- the stack pointer from it), the slots written (the live ones, see
-- 'liveAt'), whether the stack pointers are recorded in @Ctx@ (an exit)
-- or not (an unwind, where the callee that exited has recorded them),
-- the frame record for the binding being unwound (its index and depth),
-- and the enclosing inline bindings (index and base of each).
data SharedKey = SharedKey !Int !(Deque Int) !Bool !(Maybe (Pair Int Int)) !(Deque (Pair Int Int))
  deriving (Eq, Ord)

-- | A shared write-back block: its label, the environment it is generated
-- in (its enclosing bindings are those of the key), and the blocks that
-- branch to it, each with the status it returns.
data Shared = Shared !Text !FnEnv !(Deque (Pair Text Text))

-- | The registers 'closureCallee' leaves for 'copyCaptured': the two
-- segment arrays and the element count.
data Captured = Captured !Text !Text !Text

type Gen = State GS

-- | 'State.put' with the state evaluated first, as 'modify'' does.
put :: GS -> Gen ()
put s = s `seq` State.put s

-- | The state for a fresh function: nothing generated, the given cells to
-- hand out, the given auxiliary functions known.
initialState :: Int -> Cells -> AuxMemo -> Bool -> GS
initialState maxK cells known worker =
  GS
    { gsFresh = 0,
      gsBlocks = D.empty,
      gsCur = Pair "head" D.empty,
      gsExits = D.empty,
      gsNExits = 0,
      gsFrames = D.empty,
      gsNFrames = 0,
      gsMaxK = maxK,
      gsKinds = IM.empty,
      gsPlain = IS.empty,
      gsUsesWitness = False,
      gsFailed = Nothing,
      gsWhere = "",
      gsAuxText = D.empty,
      gsAuxCells = D.empty,
      gsNAux = 0,
      gsCells = cells,
      gsNotes = D.empty,
      gsCaptured = Nothing,
      gsAuxMemo = known,
      gsMaxPool = -1,
      gsMaxExitArgs = 0,
      gsDeferred = D.empty,
      gsNotWorker = False,
      gsWorker = worker,
      gsShared = Map.empty,
      gsDescs = Map.empty,
      gsDescText = D.empty,
      gsChain = Map.empty
    }

-- | Gives up on the function (or on what 'attempt' is trying).
failWith :: Text -> Gen ()
failWith why = modify' (\s -> s {gsFailed = Just $! (why <> (if gsWhere s == "" then "" else " at " <> gsWhere s))})

fresh :: Text -> Gen Text
fresh base = do
  n <- gets gsFresh
  modify' (\s -> s {gsFresh = n + 1})
  pure ("%" <> base <> "." <> tshow n)

freshLabel :: Text -> Gen Text
freshLabel base = do
  n <- gets gsFresh
  modify' (\s -> s {gsFresh = n + 1})
  pure (base <> "." <> tshow n)

emit :: Text -> Gen ()
emit i = modify' (\s -> let !(Pair l is) = gsCur s in s {gsCur = Pair l (is |> i)})

-- | The label of the block being written.
curLabel :: Gen Text
curLabel = gets (\s -> let !(Pair l _) = gsCur s in l)

-- | Ends the current block (which must have been terminated) and starts another.
startBlock :: Text -> Gen ()
startBlock label = modify' $ \s -> s {gsBlocks = gsBlocks s |> gsCur s, gsCur = Pair label D.empty}

-- | Generates a block off to the side, then returns to the current one.
sideBlock :: Text -> Gen () -> Gen Text
sideBlock base body = do
  label <- if base == "grow" || base == "stale" then pure base else freshLabel base
  sideBlockNamed label body
  pure label

sideBlockNamed :: Text -> Gen () -> Gen ()
sideBlockNamed label body = do
  cur <- gets gsCur
  modify' (\s -> s {gsCur = Pair label D.empty})
  body
  modify' $ \s -> s {gsBlocks = gsBlocks s |> gsCur s, gsCur = cur}

useK :: Int -> Gen ()
useK k
  | k < 0 = failWith ("refers to a slot below the frame (offset " <> tshow k <> ")")
  | otherwise = modify' (\s -> s {gsMaxK = max (gsMaxK s) k})

uSlot, bSlot :: Int -> Text
uSlot k = "%u" <> tshow k
bSlot k = "%b" <> tshow k

-- | Slot offsets start at 1; offset 0 and below belong to the caller.
useSlot :: Int -> Gen ()
useSlot k
  | k < 1 = failWith ("refers to a slot below the frame (offset " <> tshow k <> ")")
  | otherwise = useK k

slotKind :: Int -> Gen (Maybe Text)
slotKind k = gets (IM.lookup k . gsKinds)

-- | Marks slot @k@ as holding the boolean @c@ (an i1) with no closure.
setBoolKind :: Int -> Text -> Gen ()
setBoolKind k c = useSlot k >> modify' (\s -> s {gsKinds = IM.insert k c (gsKinds s)})

clearKind :: Int -> Gen ()
clearKind k = modify' (\s -> s {gsKinds = IM.delete k (gsKinds s), gsPlain = IS.delete k (gsPlain s)})

-- | Marks slot @k@ as holding a value that cannot be a witness.
markPlain :: Int -> Gen ()
markPlain k = modify' (\s -> s {gsPlain = IS.insert k (gsPlain s)})

-- | The register holding the pool's witness closure with @k@ fields,
-- loaded once at entry ('entryBlock').
witnessClosure :: Int -> Gen Text
witnessClosure k = do
  modify' (\s -> s {gsUsesWitness = True})
  pure ("%witness" <> tshow k)

-- | Whether a function's section can yield a witness (an unboxed
-- constructor, Unison.Runtime.Wide) as its result: it yields a wide
-- variable or a constructor built in tail position, or ends in a call,
-- whose result is unknown. The result of a call to a function that
-- cannot is marked 'gsPlain'.
mayYieldWitness :: MSection -> Bool
mayYieldWitness = \case
  Yield args -> case args of
    VArgR _ l -> wideOn && l == wideWidth
    _ -> False
  Ins (PackWide _ True _) _ -> True
  Ins _ rest -> mayYieldWitness rest
  Let _ _ _ body _ -> mayYieldWitness body
  Match _ br -> arms br
  NMatch _ _ br -> arms br
  DMatch _ _ br -> arms br
  RMatch _ pu br -> mayYieldWitness pu || any (arms . snd) (EC.mapToList br)
  Die _ -> False
  Exit -> False
  _ -> True
  where
    arms = \case
      Test1 _ a b -> arm a || mayYieldWitness b
      Test2 _ a _ b c -> arm a || arm b || mayYieldWitness c
      TestW df m -> mayYieldWitness df || any (arm . snd) (EC.mapToList m)
      TestT df m -> mayYieldWitness df || any mayYieldWitness (Map.elems m)
      TestY df m -> mayYieldWitness df || any mayYieldWitness (Map.elems m)
    arm (Arm _ a) = mayYieldWitness a

-- | Runs a generator and puts the slot kinds back afterwards: for code
-- (a branch arm, an inline binding) after which control rejoins other paths.
withKinds :: Gen a -> Gen a
withKinds g = do
  ks <- gets gsKinds
  pl <- gets gsPlain
  r <- g
  modify' (\s -> s {gsKinds = ks, gsPlain = pl})
  pure r

loadU :: Int -> Gen Text
loadU k = do
  useSlot k
  slotKind k >>= \case
    Just _ -> pure "-1" -- a boxed value's word
    Nothing -> do
      v <- fresh "u"
      emit (v <> " = load i64, ptr " <> uSlot k)
      pure v

-- | The closure in slot @k@; a boolean held as an i1 is materialized here.
loadB :: Int -> Gen Text
loadB k = do
  useSlot k
  slotKind k >>= \case
    -- the two closures are loaded here, not at entry: most functions
    -- only need them where they exit
    -- (and the pool's address with them, so that it needn't be kept
    -- across calls for this)
    Just c -> boolClosure c
    Nothing -> do
      v <- fresh "b"
      emit (v <> " = load ptr, ptr " <> bSlot k)
      pure v

storeU :: Int -> Text -> Gen ()
storeU k v = useSlot k >> clearKind k >> emit ("store i64 " <> v <> ", ptr " <> uSlot k)

storeB :: Int -> Text -> Gen ()
storeB k v = useSlot k >> clearKind k >> emit ("store ptr " <> v <> ", ptr " <> bSlot k)

-- | Address of stack index @fp + k@ in the unboxed or boxed stack.
stackAddrU, stackAddrB :: Int -> Gen Text
stackAddrU k = do
  f <- fpPlus k
  stk <- stackReg "%ustk"
  a <- fresh "ua"
  emit (a <> " = getelementptr i64, ptr " <> stk <> ", i64 " <> f)
  pure a
stackAddrB k = do
  f <- fpPlus k
  stk <- stackReg "%bstk"
  a <- fresh "ba"
  emit (a <> " = getelementptr ptr, ptr " <> stk <> ", i64 " <> f)
  pure a

-- | The register holding the address of a Unison stack (@%ustk@ or
-- @%bstk@). Loaded at entry, except in a worker, which loads it from
-- @Ctx@ wherever it is used (see 'gsWorker').
stackReg :: Text -> Gen Text
stackReg name = do
  lazy <- gets gsWorker
  if lazy
    then do
      r <- fresh (UT.drop 1 name)
      emit (r <> " = load ptr, ptr " <> name <> ".a")
      pure r
    else pure name

-- | A register holding @fp + k@, computed here. (The entry block has
-- its own, for the argument loads and the stack check. Sharing those
-- would keep them alive across every call for the sake of the exit
-- paths, which are where most uses are, and the register allocator would
-- rather save them than compute them again.) Using a slot offset records
-- it, so that the stack check covers it.
fpPlus :: Int -> Gen Text
fpPlus k = do
  useK k
  r <- fresh "fpk"
  emit (r <> " = add i64 %fp, " <> tshow k)
  pure r

ctxField :: Env -> (CtxOffsets -> Int) -> Gen Text
ctxField env f = do
  a <- fresh "ctx"
  emit (a <> " = getelementptr i8, ptr %ctx, i64 " <> tshow (f (envCtx env)))
  pure a

-- | Room for @words@ words of heap. The fast path bumps the context's copy
-- of the current allocation block's free pointer against a limit, as
-- compiled Haskell does with Hp and HpLim; the limit is the nearer of the
-- block's end and the allocation budget's end, so the budget costs nothing
-- here. When the object doesn't fit (or there is no block yet, or the budget
-- is used up) the slow path calls the allocator, which also moves the
-- context on to the new block. See "Allocation" in jit_rt.c. The caller
-- writes every word of the object before anything else can happen.
allocWords :: Env -> Int -> Gen Text
allocWords env words = do
  hpA <- ctxField env oHp
  hp <- fresh "hp"
  emit (hp <> " = load ptr, ptr " <> hpA)
  hp' <- fresh "hp.new"
  emit (hp' <> " = getelementptr i64, ptr " <> hp <> ", i64 " <> tshow words)
  limA <- ctxField env oHpLim
  lim <- fresh "hplim"
  emit (lim <> " = load ptr, ptr " <> limA)
  full <- fresh "full"
  emit (full <> " = icmp ugt ptr " <> hp' <> ", " <> lim)
  fastL <- freshLabel "alloc.fast"
  slowL <- freshLabel "alloc.slow"
  joinL <- freshLabel "alloc.join"
  emit ("br i1 " <> full <> ", label %" <> slowL <> ", label %" <> fastL <> unlikely)
  startBlock fastL
  emit ("store ptr " <> hp' <> ", ptr " <> hpA)
  emit ("br label %" <> joinL)
  startBlock slowL
  slowObj <- fresh "obj.slow"
  emit (slowObj <> " = call ptr @unison_jit_alloc_words(ptr %ctx, i64 " <> tshow words <> ")")
  emit ("br label %" <> joinL)
  startBlock joinL
  obj <- fresh "obj"
  emit (obj <> " = phi ptr [ " <> hp <> ", %" <> fastL <> " ], [ " <> slowObj <> ", %" <> slowL <> " ]")
  pure obj

-- ---------------------------------------------------------------------------
-- Exits

data FnEnv = FnEnv
  { feEnv :: !Env,
    -- | the LLVM function's name; auxiliary functions are named after it
    feName :: !Text,
    feCix :: !CombIx,
    -- | slots loaded at entry: the combinator's arity, or for an auxiliary
    -- function the depth it starts at
    feArity :: !Int,
    feFrameSize :: !Int,
    feCell :: !(Ptr NativeCell),
    -- | the loop head, for self tail calls; an auxiliary function has none
    feHead :: !(Maybe Text),
    -- | the frame base: the frame offset the interpreter's @fp@ points at
    -- when it enters this function. Zero for a combinator. An auxiliary
    -- function generated inside an inline binding has the binding's base,
    -- and the interpreter holds a @Push@ frame for the binding's body. Slot
    -- offsets stay relative to the combinator's frame throughout.
    feBase :: !Int,
    -- | registers holding the type-tag and boolean closures, loaded at entry
    feTagChar, feTagFloat, feTagInt, feTagNat :: !Text,
    -- | the inline @Let@ bindings the code being generated is inside of,
    -- innermost first
    feEnclosing :: !(Deque Enclosing),
    -- | The function is being generated as a /worker/ (design.md,
    -- "Workers"): its arguments arrive as LLVM parameters instead of on the
    -- Unison stack, and it returns @{status, u, b}@, its one result in
    -- registers. The Unison stack is written only when something exits.
    -- The function the cell points to is then a wrapper around it.
    feWorker :: !Bool,
    -- | a worker returning one result pair (see 'Worker')
    feNarrow :: !Bool,
    -- | a product-return worker, returning this many pairs (see 'Worker')
    feStatic :: !(Maybe Int),
    -- | Set while generating a worker's /fast entry/: the function its
    -- callers call, which holds only the paths that need nothing checked
    -- (no stack room, no poll: they can't exit, call or loop) and return
    -- at once, a base case typically. Any other path tail calls the full
    -- worker, named here, which starts again from the top.
    feFast :: !(Maybe Text),
    -- | the symbol of the LLVM function being generated
    feSym :: !Text,
    -- | the function gets internal linkage (see 'envInternal'); only the
    -- function the cell points to, not its auxiliary functions
    feInternal :: !Bool,
    -- | an affine handler case's environment switch this code is inside
    -- of (see 'genInLocal'): the switch is in force until the case's
    -- @Yield@, and every exit until then writes a @Local@ frame record
    feLocal :: !(Maybe Local)
  }

-- | An environment switch in force (a native @InLocal@): the register
-- holding the environment to switch back to, and how many inline bindings
-- the code was inside of when the switch was made, which says where its
-- @Local@ frame goes among the bindings' records and which @Yield@ ends it.
data Local = Local
  { loHenv0 :: !Text,
    loDepth :: !Int
  }

-- | Whether a @Yield@ here ends the environment switch in force: it is at
-- the depth the switch was made at. A tail call here would leave the
-- switch in force with nothing to end it, so tail calls are exits then.
localEnds :: FnEnv -> Bool
localEnds fe = case feLocal fe of
  Just lo -> loDepth lo == D.size (feEnclosing fe)
  Nothing -> False

-- | An inline @Let@ binding being generated. Inside it, the interpreter's
-- view is a fresh frame starting at @enBase@ (its @ap = fp = sp0@), so
-- exits write a frame record for it, and a @Yield@ delivers the results
-- to the body instead of returning.
data Enclosing = Enclosing
  { -- | frame table index
    enIndex :: !Int,
    -- | frame offset of the binding's frame base
    enBase :: !Int,
    -- | label of the body block
    enBody :: !Text,
    -- | number of results the body expects
    enResults :: !Int,
    -- | the slots the body reads once it runs (see 'liveAt')
    enLive :: !(Maybe IS.IntSet)
  }

-- | The slots the bodies of the enclosing bindings read once they run,
-- which an exit or unwind inside a binding has to write back as well as
-- what the resumed code itself reads.
enclosingLive :: FnEnv -> Maybe IS.IntSet
enclosingLive fe = foldr (\e acc -> enLive e <+> acc) (Just IS.empty) (feEnclosing fe)

-- | 'Live.liveAt' with this module's combinators for the bodies of its
-- lets.
liveAt :: Env -> Int -> Int -> MSection -> Maybe IS.IntSet
liveAt env = Live.liveAt (\w -> case EC.lookup w (envCombs env) of Just (Comb (LamI a _ _ _) _) -> Just a; _ -> Nothing)

-- | The slots that have to be on the Unison stack when this exit is
-- taken at depth @d@: what the interpreter reads when it carries on from
-- there, and what the enclosing bindings' bodies read afterwards.
-- Nothing for an exit that calls the function again from its entry
-- (every slot).
exitLive :: FnEnv -> Int -> Exit -> Maybe IS.IntSet
exitLive fe d = \case
  Resume _ sect -> liveAt env base d sect <+> enclosingLive fe
  CallOut _ instr rest n _ -> instrReads base d instr <+> liveAt env base (d + n) rest <+> enclosingLive fe
  Named _ e -> exitLive fe d e
  _ -> Nothing
  where
    env = feEnv fe
    base = currentBase fe

-- | The frame base the interpreter would see: @fp@ for the function's own
-- frame, or the innermost inline binding's base.
frameBase :: FnEnv -> Gen Text
frameBase fe = fpPlus (currentBase fe)

-- | The frame offset of the interpreter's current frame base.
currentBase :: FnEnv -> Int
currentBase fe = case feEnclosing fe of
  Empty -> feBase fe
  e :<| _ -> enBase e

-- | Writes the frame records for every enclosing inline binding,
-- innermost first (the order a chain of native callers would write them).
unwindEnclosing :: FnEnv -> Gen ()
unwindEnclosing fe = go (feEnclosing fe)
  where
    go Empty = pure ()
    go (e :<| outer) = do
      let !(Pair fsz asz) = case outer of
            Empty -> Pair (enBase e - feBase fe) Nothing
            o :<| _ -> Pair (enBase e - enBase o) (Just "0")
      writeRecord (feEnv fe) (enIndex e) fsz asz
      go outer

-- | Writes one frame record. The pending-argument count is @fp - ap@
-- unless given.
writeRecord :: Env -> Int -> Int -> Maybe Text -> Gen ()
writeRecord env ix fsz masz = do
  fr <- ctxField env oFrames
  frp <- fresh "frames"
  emit (frp <> " = load ptr, ptr " <> fr)
  nfa <- ctxField env oNFrames
  nf <- fresh "nf"
  emit (nf <> " = load i64, ptr " <> nfa)
  -- the buffer's capacity is a bound the C stack budget implies; check it
  -- rather than trust it (jit_exit.c does the same for the call path)
  mfa <- ctxField env oMaxFrames
  mf <- fresh "maxf"
  emit (mf <> " = load i64, ptr " <> mfa)
  full <- fresh "full"
  emit (full <> " = icmp sge i64 " <> nf <> ", " <> mf)
  fullL <- freshLabel "frames.full"
  okL <- freshLabel "frames.ok"
  emit ("br i1 " <> full <> ", label %" <> fullL <> ", label %" <> okL <> unlikely)
  startBlock fullL
  emit "call void @unison_jit_exit_fail()"
  emit "unreachable"
  startBlock okL
  off <- fresh "off"
  emit (off <> " = mul i64 " <> nf <> ", 3")
  rec0 <- fresh "rec"
  emit (rec0 <> " = getelementptr i64, ptr " <> frp <> ", i64 " <> off)
  emit ("store i64 " <> frameRef ix <> ", ptr " <> rec0)
  rec1 <- fresh "rec"
  emit (rec1 <> " = getelementptr i64, ptr " <> rec0 <> ", i64 1")
  emit ("store i64 " <> tshow fsz <> ", ptr " <> rec1)
  rec2 <- fresh "rec"
  emit (rec2 <> " = getelementptr i64, ptr " <> rec0 <> ", i64 2")
  asz <- case masz of
    Just a -> pure a
    Nothing -> do
      a <- fresh "asz"
      emit (a <> " = sub i64 %fpb, %ap")
      pure a
  emit ("store i64 " <> asz <> ", ptr " <> rec2)
  nf' <- fresh "nf"
  emit (nf' <> " = add i64 " <> nf <> ", 1")
  emit ("store i64 " <> nf' <> ", ptr " <> nfa)

-- | Adds an exit and returns its global index.
addExit :: Env -> Exit -> Gen Int
addExit _env e = do
  n <- gets gsNExits
  modify' (\s -> s {gsExits = gsExits s |> e, gsNExits = n + 1})
  pure n

-- | Adds a frame table entry and returns its global index.
addFrame :: Env -> Frame -> Gen Int
addFrame _env f = do
  n <- gets gsNFrames
  modify' (\s -> s {gsFrames = gsFrames s |> f, gsNFrames = n + 1})
  pure n

-- | The non-moving collector's write barrier (design.md, "The write
-- barrier"): before a pointer store into the boxed stack or a mutable
-- array, the pointer it overwrites goes to the collector, while a mark is
-- in progress (the context's flag, the RTS's at entry, constant for the
-- run). Only generated when the process runs under @+RTS -xn@, so the
-- default build is unchanged; @UNISON_JIT_DISABLE=nmbarrier@ leaves it out
-- there too (the control for the stress test).
pushOld :: FnEnv -> [Text] -> Gen ()
pushOld fe addrs
  | rNonmoving (envRts env),
    enabled fe "nmbarrier",
    not (null addrs) = do
      flagA <- ctxField env oNmBarrier
      flag <- fresh "nm"
      emit (flag <> " = load i64, ptr " <> flagA)
      on <- fresh "nm.on"
      emit (on <> " = icmp ne i64 " <> flag <> ", 0")
      pushL <- freshLabel "nm.push"
      joinL <- freshLabel "nm.join"
      emit ("br i1 " <> on <> ", label %" <> pushL <> ", label %" <> joinL <> unlikely)
      startBlock pushL
      forM_ addrs $ \a -> do
        old <- fresh "old"
        emit (old <> " = load ptr, ptr " <> a)
        emit ("call void @unison_jit_push_old(ptr %ctx, ptr " <> old <> ")")
      emit ("br label %" <> joinL)
      startBlock joinL
  | otherwise = pure ()
  where
    env = feEnv fe

-- | Writes the given slots back to the Unison stack.
writeSlots :: FnEnv -> Deque Int -> Gen ()
writeSlots fe slots = unless (null slots) $ do
  -- the frame's address on each stack once, then constant offsets
  f <- fpPlus 0
  ustk <- stackReg "%ustk"
  ub <- fresh "ufr"
  emit (ub <> " = getelementptr i64, ptr " <> ustk <> ", i64 " <> f)
  bstk <- stackReg "%bstk"
  bb <- fresh "bfr"
  emit (bb <> " = getelementptr ptr, ptr " <> bstk <> ", i64 " <> f)
  forM_ slots $ \k -> do
    useK k
    u <- loadU k
    ua <- fresh "ua"
    emit (ua <> " = getelementptr i64, ptr " <> ub <> ", i64 " <> tshow k)
    emit ("store i64 " <> u <> ", ptr " <> ua)
    b <- loadB k
    ba <- fresh "ba"
    emit (ba <> " = getelementptr ptr, ptr " <> bb <> ", i64 " <> tshow k)
    pushOld fe [ba]
    emit ("store ptr " <> b <> ", ptr " <> ba)

-- | A stress-mode countdown on a pair of Ctx fields; gives an i1 that is
-- true every Nth time.
stressFire :: Env -> (CtxOffsets -> Int) -> (CtxOffsets -> Int) -> Gen Text
stressFire env oLeft oEvery = do
  left <- ctxField env oLeft
  n <- fresh "left"
  emit (n <> " = load i64, ptr " <> left)
  n' <- fresh "left"
  emit (n' <> " = sub i64 " <> n <> ", 1")
  fire <- fresh "fire"
  emit (fire <> " = icmp sle i64 " <> n' <> ", 0")
  every <- ctxField env oEvery
  ev <- fresh "every"
  emit (ev <> " = load i64, ptr " <> every)
  reset <- fresh "reset"
  emit (reset <> " = select i1 " <> fire <> ", i64 " <> ev <> ", i64 " <> n')
  emit ("store i64 " <> reset <> ", ptr " <> left)
  pure fire

-- | Loads the callee's code pointer from its cell. Gives the pointer and
-- an i1 saying whether the callee must be treated as not compiled. A
-- callee defined in this module is named directly, and is always there
-- (except under the callee stress mode, which keeps the cell path tested).
loadCallee :: Env -> Ptr NativeCell -> Gen (Pair Text Text)
loadCallee env cell
  | not (envStressCallee env), Just name <- Map.lookup cell (envLocal env) = pure (Pair ("@" <> name) "false")
loadCallee env cell = do
  let WordPtr addr = ptrToWordPtr cell
  fnp <- fresh "fn"
  emit (fnp <> " = load ptr, ptr inttoptr (i64 " <> tshow addr <> " to ptr)")
  isNull <- fresh "isnull"
  emit (isNull <> " = icmp eq ptr " <> fnp <> ", null")
  if envStressCallee env
    then do
      fire <- stressFire env oStressCalleeLeft oStressCallee
      skip <- fresh "skip"
      emit (skip <> " = or i1 " <> isNull <> ", " <> fire)
      pure (Pair fnp skip)
    else pure (Pair fnp isNull)

-- | Loads the callee's register entry from its cell (see
-- 'genRegisterEntry'). Gives the pointer and an i1 saying there is none:
-- the callee is not compiled, or has no worker, and the call goes through
-- the uniform entry instead ('loadCallee'). Under the callee stress mode
-- the entry is passed over now and then, so that the other path stays
-- tested.
loadRegisterEntry :: Env -> Ptr NativeCell -> Gen (Pair Text Text)
loadRegisterEntry env cell = do
  let WordPtr addr = ptrToWordPtr cell
  fnp <- fresh "fx"
  -- acquire: the entry is installed before the code, after the module's
  -- tables (see MCode.readNativeCode)
  emit (fnp <> " = load atomic ptr, ptr inttoptr (i64 " <> tshow (addr + fromIntegral nativeRegisterEntryOffset) <> " to ptr) acquire, align 8")
  isNull <- fresh "nox"
  emit (isNull <> " = icmp eq ptr " <> fnp <> ", null")
  if envStressCallee env
    then do
      fire <- stressFire env oStressCalleeLeft oStressCallee
      skip <- fresh "skip"
      emit (skip <> " = or i1 " <> isNull <> ", " <> fire)
      pure (Pair fnp skip)
    else pure (Pair fnp isNull)

-- | A block that writes the frame back to the Unison stack, records the
-- stack pointers in @Ctx@, and returns the exit's index. @d@ is the frame
-- depth at the exit point; every slot 1..d is written back.
exitBlock :: FnEnv -> Int -> Exit -> Gen Text
exitBlock = exitBlockNamed "exit"

exitBlockNamed :: Text -> FnEnv -> Int -> Exit -> Gen Text
exitBlockNamed base fe d e = do
  ix <- addExit (feEnv fe) e
  sideBlock base (joinShared fe d (exitLive fe d e) True Nothing (exitRef ix))

-- | Ends the current block by branching to the function's write-back
-- block for the given key (see 'SharedKey'), which returns @status@ for
-- this path. One such block serves every exit and unwind that writes the
-- same thing, with the status as a phi: the write-back is most of a
-- function's code otherwise (a slot is a load, an address and a store on
-- each stack, for every slot at every exit; 72% of the lines of the
-- suite's largest module on 2026-10-09). LLVM's mem2reg turns the slot
-- loads of the shared block into phis of their own.
--
-- Only the slots in @live@ are written (every slot up to @d@ when it is
-- Nothing): the rest are never read again, see 'liveAt'.
--
-- A slot holding a boolean as an i1 register has no value in its
-- allocas; the shared block can't know which paths those are, so the
-- closure is built and stored here, on the cold path, before the branch.
joinShared :: FnEnv -> Int -> Maybe IS.IntSet -> Bool -> Maybe (Pair Int Int) -> Text -> Gen ()
joinShared fe d live isExit ownFrame status
  | envExitCall (feEnv fe) = joinCall fe d live isExit ownFrame status
  | otherwise = joinBlock fe d live isExit ownFrame status

-- | The slots a write-back writes: the live ones up to the depth.
liveSlots :: Int -> Maybe IS.IntSet -> Deque Int
liveSlots d = \case
  Nothing -> D.fromFunction d (+ 1)
  Just live -> IS.foldl' (\acc k -> if k <= d then acc |> k else acc) D.empty live

-- | Ends the current block with the write-back as one call to the IR
-- routine @unison_jit_exit_frame@ (cbits/jit_exit.c), the live slots
-- stored into an argument block (@%xargs@, one alloca per function in the
-- entry block, sized by 'gsMaxExitArgs') and the rest (what to do with
-- them: the offsets, the depth, the frame records) as a constant
-- descriptor of the module, then returns the status. The site is then
-- two stores per slot and one call, where the blocks of 'joinBlock' are
-- six instructions per slot, and nothing else of the write-back goes
-- through the optimizer or the backend. (The block rather than variadic
-- arguments: the routine is IR generated once for every target, and a
-- variadic function's IR carries the target's va_list ABI.) The routine has the @preserve_most@ convention: a callee's
-- exit inlined into its caller is followed by the caller's unwind, two
-- calls in a row with the caller's live values across the first, and
-- under the C convention those would need callee-saved registers, which
-- the function then saves at every entry (Collatz 4% slower). The
-- default since 2026-10-09 (@UNISON_JIT_EXITS@). A site with many live
-- slots shares the stores into the block with the function's other sites
-- ('joinChain').
joinCall :: FnEnv -> Int -> Maybe IS.IntSet -> Bool -> Maybe (Pair Int Int) -> Text -> Gen ()
joinCall fe d live isExit ownFrame status = do
  let slots = liveSlots d live
      base = feBase fe
      es = feEnclosing fe
      -- the records, as 'flushShared' writes them: the binding being
      -- unwound, then the enclosing bindings innermost first, each with
      -- its frame size relative to the next binding out, and the Local
      -- frame of an environment switch in force (see 'genInLocal') where
      -- the switch was made, after the bindings entered since. The pending
      -- count of the outermost record is -1 ("fpb - ap", computed by the
      -- routine) and 0 for the rest.
      own = case ownFrame of
        Nothing -> D.empty
        Just (Pair ix fdepth) -> D.singleton (Pair ix (fdepth - currentBase fe))
      enclosing = case foldr (\e (Pair outer acc) -> Pair (enBase e) (Pair (enIndex e) (enBase e - outer) <| acc)) (Pair base D.empty) es of
        Pair _ acc -> acc
      ordered = case feLocal fe of
        Nothing -> own >< enclosing
        Just lo -> let inner = D.size es - loDepth lo in own >< D.take inner enclosing >< (Pair (-1) 0 <| D.drop inner enclosing)
      nrecs = D.size ordered
      chain = envExitChain (feEnv fe) && D.size slots > chainMinSlots
      flags = (if isExit then 1 else 0) + (if null es && isNothing (feLocal fe) then 2 else 0) + (if chain then 4 else 0) :: Int
      header = D.fromList [flags, currentBase fe, base, d, D.size slots, nrecs]
      -- a record's first word is a frame index (a placeholder until the
      -- module's tables are registered), or -1 for an environment switch
      recWords = case foldl' recText (Pair (1 :: Int) D.empty) ordered of
        Pair _ acc -> acc
      recText (Pair i acc) (Pair ix size) =
        Pair (i + 1) (acc |> (if ix >= 0 then frameRef ix else tshow ix) |> tshow size |> (if i == nrecs then "-1" else "0"))
      contents = intercalateT ", " (fmap ("i64 " <>) (fmap tshow (header >< slots) >< recWords))
  when isExit (useK d)
  vals <- if chain then pure D.empty else forM slots $ \k -> useK k >> (Pair <$> loadU k <*> loadB k)
  descs <- gets gsDescs
  name <- case Map.lookup contents descs of
    Just n -> pure n
    Nothing -> do
      let n = "@" <> feSym fe <> ".x" <> tshow (Map.size descs)
          n' = tshow (D.size header + D.size slots + 3 * nrecs)
      modify' $ \s ->
        s
          { gsDescs = Map.insert contents n descs,
            gsDescText = gsDescText s |> (n <> " = private unnamed_addr constant [" <> n' <> " x i64] [" <> contents <> "]")
          }
      pure n
  if chain then joinChain fe slots name status else joinArgs fe vals name status

-- | The end of a 'joinCall' site that stores its own arguments: the live
-- values into the argument block, then the call.
joinArgs :: FnEnv -> Deque (Pair Text Text) -> Text -> Text -> Gen ()
joinArgs fe vals name status = do
  -- the live values into the argument block: a word and a pointer per
  -- slot, then the Local environment when there is one
  let words = foldMap (\(Pair u b) -> D.singleton (Pair "i64" u) |> Pair "ptr" b) vals >< maybe D.empty (\lo -> D.singleton (Pair "ptr" (loHenv0 lo))) (feLocal fe)
  -- at least one word: the call passes the block whether or not the
  -- site stores anything in it (a site with no live slots, such as an
  -- exit from a frame of size 0, stores nothing), and 'entryBlock'
  -- allocates the block only when the count is positive
  modify' (\s -> s {gsMaxExitArgs = max (gsMaxExitArgs s) (max 1 (D.size words))})
  foldM_
    ( \i (Pair ty v) -> do
        a <- fresh "xa"
        emit (a <> " = getelementptr inbounds i64, ptr %xargs, i64 " <> tshow i)
        emit ("store " <> ty <> " " <> v <> ", ptr " <> a)
        pure (i + 1)
    )
    (0 :: Int)
    words
  -- the routine doesn't hand the status back: returning what was passed
  -- keeps it a constant here, so that LLVM still knows the function's
  -- range of statuses (a caller folds its checks of them with it)
  emit ("call preserve_mostcc void @unison_jit_exit_frame(ptr %ctx, ptr " <> name <> ", i64 %fp, i64 %ap, ptr %xargs)")
  retStatus fe status

-- | The end of a 'joinCall' site under @UNISON_JIT_EXITS=chain@ (the
-- default; @call@ makes every site store its own arguments): the
-- stores into the argument block are shared with the function's other
-- sites. A site's own stores are a load, an address and a store on each
-- half of every live slot, and in straight-line code the live slots grow
-- with the function's length (a tuple of n calls keeps every earlier
-- result live at each later call), so the sites together were quadratic
-- in it: 88% of the lines of the test transcript's largest modules.
--
-- Slot @k@ has a fixed place in the block here (words @2k-1@ and @2k@;
-- word 0 is the Local environment's), so the store of a slot is the same
-- code at every site, and there is one block for each slot on top of each
-- distinct set of lower live slots: it stores the slot and branches to
-- the block for the next lower one, and the last makes the call. The
-- site records its descriptor and status and branches to the block of
-- its highest live slot. Two sites share the blocks of the slots below
-- the lowest one they differ in, so a site whose live slots are an
-- earlier site's plus higher ones adds blocks for the new ones only, and
-- the blocks are never more than the stores of the sites were.
--
-- Finding a site's blocks is a lookup per live slot ('gsChain'), whether
-- or not the block exists, so the generator's own work is still the sum
-- of the live slots over the sites.
--
-- A slot holding a boolean as an i1 register has no value in its
-- allocas, and the shared blocks can't know which paths those are, so the
-- closure is built and stored here before the branch (as 'joinBlock').
--
-- Only a site with more than 'chainMinSlots' live slots does this; one
-- with fewer stores its own arguments ('joinArgs'), which bounds what the
-- sites that don't share can add up to, and leaves the code of a small
-- function as it was: with every site sharing, the hot paths of small
-- recursive functions were slower (fib 14%, Collatz 13%), the shared
-- blocks' phis and the larger argument block being the difference in
-- their code.
joinChain :: FnEnv -> Deque Int -> Text -> Text -> Gen ()
joinChain fe slots name status = do
  kinds <- gets gsKinds
  forM_ slots $ \k -> do
    useK k
    when (IM.member k kinds) $ do
      b <- loadB k
      emit ("store i64 -1, ptr " <> uSlot k)
      emit ("store ptr " <> b <> ", ptr " <> bSlot k)
  forM_ (feLocal fe) $ \lo -> emit ("store ptr " <> loHenv0 lo <> ", ptr %xargs")
  emit ("store ptr " <> name <> ", ptr %xdesc")
  emit ("store i64 " <> status <> ", ptr %xstatus")
  -- lowest slot first: the blocks of the low slots are the shared ones
  n <- foldM chainBlock 0 slots
  modify' (\s -> s {gsMaxExitArgs = max (gsMaxExitArgs s) (2 * foldl' max 0 slots + 1)})
  emit ("br label %" <> chainLabel n)
  where
    chainBlock below k = do
      known <- gets gsChain
      case Map.lookup (Pair k below) known of
        Just n -> pure n
        Nothing -> do
          let n = Map.size known + 1
          modify' (\s -> s {gsChain = Map.insert (Pair k below) n known})
          pure n

-- | The most live slots a site stores itself; with more, the stores
-- are shared (see 'joinChain').
chainMinSlots :: Int
chainMinSlots = 4

chainLabel :: Int -> Text
chainLabel 0 = "wbcall"
chainLabel n = "wbslot." <> tshow n

-- | Generates the function's shared argument-store blocks (see
-- 'joinChain'), and the block that calls the exit routine with the
-- descriptor and returns the status the site recorded.
flushChain :: FnEnv -> Gen ()
flushChain fe = do
  chain <- gets gsChain
  unless (Map.null chain) $ do
    modify' (\s -> s {gsKinds = IM.empty})
    forM_ (Map.toList chain) $ \(Pair k below, n) ->
      sideBlockNamed (chainLabel n) $ do
        u <- loadU k
        b <- loadB k
        ua <- fresh "xa"
        emit (ua <> " = getelementptr inbounds i64, ptr %xargs, i64 " <> tshow (2 * k - 1))
        emit ("store i64 " <> u <> ", ptr " <> ua)
        ba <- fresh "xa"
        emit (ba <> " = getelementptr inbounds i64, ptr %xargs, i64 " <> tshow (2 * k))
        emit ("store ptr " <> b <> ", ptr " <> ba)
        emit ("br label %" <> chainLabel below)
    sideBlockNamed (chainLabel 0) $ do
      d <- fresh "xd"
      emit (d <> " = load ptr, ptr %xdesc")
      st <- fresh "xst"
      emit (st <> " = load i64, ptr %xstatus")
      emit ("call preserve_mostcc void @unison_jit_exit_frame(ptr %ctx, ptr " <> d <> ", i64 %fp, i64 %ap, ptr %xargs)")
      retStatus fe st

-- | 'joinShared' with generated write-back blocks (@UNISON_JIT_EXITS=blocks@).
joinBlock :: FnEnv -> Int -> Maybe IS.IntSet -> Bool -> Maybe (Pair Int Int) -> Text -> Gen ()
joinBlock fe d live isExit ownFrame status = do
  let slots = liveSlots d live
  -- (the observing InLocal isn't generated in this mode, see 'localObservingOn')
  when (isJust (feLocal fe)) $ failWith "an environment switch with generated write-back blocks"
  kinds <- gets gsKinds
  forM_ slots $ \k -> when (IM.member k kinds) $ do
    b <- loadB k
    emit ("store i64 -1, ptr " <> uSlot k)
    emit ("store ptr " <> b <> ", ptr " <> bSlot k)
  let key = SharedKey d slots isExit ownFrame (fmap (\e -> Pair (enIndex e) (enBase e)) (feEnclosing fe))
  from <- curLabel
  shared <- gets gsShared
  label <- case Map.lookup key shared of
    Just (Shared l _ _) -> pure l
    Nothing -> freshLabel "wb"
  let pred_ = Pair status from
      entry = case Map.lookup key shared of
        Just (Shared l fe0 preds) -> Shared l fe0 (preds |> pred_)
        Nothing -> Shared label fe (D.singleton pred_)
  modify' (\s -> s {gsShared = Map.insert key entry (gsShared s)})
  emit ("br label %" <> label)

-- | Generates the function's shared write-back blocks (see 'joinShared').
flushShared :: Gen ()
flushShared = do
  shared <- gets gsShared
  modify' (\s -> s {gsKinds = IM.empty})
  forM_ (Map.toList shared) $ \(SharedKey d slots isExit ownFrame _, Shared label fe preds) ->
    sideBlockNamed label $ do
      let env = feEnv fe
      st <- fresh "st"
      emit (st <> " = phi i64 " <> intercalateT ", " (fmap (\(Pair v from) -> "[ " <> v <> ", %" <> from <> " ]") preds))
      writeSlots fe slots
      when isExit $ do
        b <- frameBase fe
        ap <- ctxField env oAp
        emit ("store i64 " <> (if null (feEnclosing fe) then "%ap" else b) <> ", ptr " <> ap)
        fp <- ctxField env oFp
        emit ("store i64 " <> b <> ", ptr " <> fp)
        sp <- ctxField env oSp
        f <- fpPlus d
        emit ("store i64 " <> f <> ", ptr " <> sp)
        -- a worker's entry doesn't raise the high-water mark; its exits do
        when (feWorker fe) (markWritten env f)
      forM_ ownFrame $ \(Pair ix fdepth) -> case feEnclosing fe of
        Empty -> writeRecord env ix (fdepth - feBase fe) Nothing
        e :<| _ -> writeRecord env ix (fdepth - enBase e) (Just "0")
      unwindEnclosing fe
      retStatus fe st

-- | Terminates the current block with a resume exit at this section.
exitResume :: FnEnv -> Int -> MSection -> Gen ()
exitResume fe d sect = case feFast fe of
  -- a fast entry can't exit (it has checked nothing): the full worker can
  Just full -> tailToFull fe full
  Nothing -> do
    l <- exitBlock fe d (Resume (feCix fe) sect)
    emit ("br label %" <> l)

-- | In a fast entry: hands the call over to the full worker, with the
-- arguments it was called with (see 'feFast').
tailToFull :: FnEnv -> Text -> Gen ()
tailToFull fe full = do
  vals <- loadSources (D.fromList [1 .. feArity fe])
  r <- fresh "r"
  args <- passArgs (feEnv fe) vals
  emit (r <> " = " <> workerTail <> " " <> workerCC <> " " <> workerRet (feWidth fe) <> " @" <> full <> "(ptr %ctx, i64 %fp.in" <> args <> ")")
  emit ("ret " <> workerRet (feWidth fe) <> " " <> r)

-- | The calling convention of workers, and how one tail calls another.
-- @tailcc@ with @musttail@ guarantees a tail call between workers of any
-- signatures; LLVM's x86-64 backend refuses guaranteed tail calls under the
-- Win64 convention ("Can't handle guaranteed tail call under win64 yet"),
-- so on Windows workers use @fastcc@ and a plain @tail call@: a sibling
-- call where the callee's stack arguments fit the caller's, an ordinary
-- call otherwise, which the C stack guard bounds (2026-10-18).
workerCC, workerTail :: Text
(workerCC, workerTail)
  | os == "mingw32" = ("fastcc", "tail call")
  | otherwise = ("tailcc", "musttail call")

-- | How many of a worker's argument pairs travel in registers, where that
-- is limited: the rest go through the context ('passArgs'), never on the C
-- stack. On arm64 a @tailcc@ function pops its own stack arguments, and
-- LLVM's backend doesn't keep track of the stack pointer around such a call:
-- it resolves frame offsets as if the stack pointer were already back in
-- place at the instructions between the call and the adjustment that
-- follows it, and the register allocator is free to put a reload there
-- (2026-12-01: @ldr x30, [sp, #240]@ between @bl@ and @sub sp, sp, #16@
-- read the slot sixteen bytes up, a boxed value where the frame pointer
-- was, in a function LLVM had inlined a call to a four-pair worker into;
-- transcripts-manual/jit-loops-crash.md). Inlining turns tail calls into
-- such calls, so no rule about which calls the generator emits avoids it.
-- With every argument in a register (x0 to x7: the context, the frame
-- pointer and three pairs) no function has stack arguments to pop.
-- x86-64's backend accounts for the pop, and keeps its stack arguments.
regPairs :: Maybe Int
regPairs
  | arch == "x86_64" = Nothing
  | otherwise = Just 3

-- | The pairs the context has room for (UNISON_JIT_WARGS in jit_rt.h).
ctxArgPairs :: Int
ctxArgPairs = 61

-- | Whether a function of this arity can have a worker: its arguments fit
-- the registers and the context.
workerArityOk :: Int -> Bool
workerArityOk a = maybe True (\r -> a <= r + ctxArgPairs) regPairs

-- | The pairs of an argument list that go in registers, and the ones that
-- go through the context with the byte offset of each one's word there.
-- @UNISON_JIT_DISABLE=ctxargs@ puts them all in the signature, as on
-- x86-64, for measuring what the context costs and for showing the bug.
splitArgs :: Env -> [a] -> ([a], [(Int, a)])
splitArgs env xs = case if "ctxargs" `elem` envDisabled env then Nothing else regPairs of
  Nothing -> (xs, [])
  Just r -> (take r xs, zip [oWArgs (envCtx env), oWArgs (envCtx env) + 16 ..] (drop r xs))

-- | The instructions that put a pair in the context, for a worker called
-- next; @tmp@ names the two addresses.
ctxArgStore :: Text -> (Int, Pair Text Text) -> [Text]
ctxArgStore tmp (off, Pair u b) =
  [ tmp <> ".u = getelementptr i8, ptr %ctx, i64 " <> tshow off,
    "store i64 " <> u <> ", ptr " <> tmp <> ".u",
    tmp <> ".b = getelementptr i8, ptr %ctx, i64 " <> tshow (off + 8),
    "store ptr " <> b <> ", ptr " <> tmp <> ".b"
  ]

-- | Arguments as a worker takes them, first to last, each after a comma:
-- the ones that go in registers. The others are stored in the context
-- here, so the call has to be the next thing emitted.
passArgs :: Env -> Deque (Pair Text Text) -> Gen Text
passArgs env vals = do
  let (regs, rest) = splitArgs env (D.toList vals)
  forM_ rest $ \a -> do
    t <- fresh "wa"
    mapM_ emit (ctxArgStore t a)
  pure (foldMap (\(Pair u b) -> ", i64 " <> u <> ", ptr " <> b) regs)

-- | A worker's parameters after the frame pointer, each after a comma:
-- @%a.u1@, @%a.b1@ and so on, the ones that come in registers. The entry
-- block loads the others under the same names ('entryBlock').
workerParams :: Env -> Int -> Text
workerParams env arity = foldMap (\k -> ", i64 %a.u" <> tshow k <> ", ptr %a.b" <> tshow k) (fst (splitArgs env [1 .. arity]))

-- | The result slots a function returns: one, or under the wide
-- convention (Unison.Runtime.Wide) the value slot and its field slots.
resultWidth :: Int
resultWidth = if wideOn then wideWidth else 1

-- | What a worker returns: the status, and when it is OK the result slots,
-- each an unboxed word and a boxed pointer. With status 'statusTailCall'
-- the first pair is instead the code pointer of a function to call and
-- the stack pointer to call it with. x86-64 returns at most three
-- integer words in registers under tailcc (LLVM refuses a musttail call
-- beyond that), so there the pairs after the first travel as doubles,
-- bitcast on both sides; arm64 has registers for them all.
workerRetTypes :: Int -> [Text]
workerRetTypes w = "i64" : "i64" : "ptr" : concat (replicate (w - 1) extra)
  where
    extra
      | arch == "aarch64" = ["i64", "ptr"]
      | otherwise = ["double", "double"]

workerRet :: Int -> Text
workerRet w = "{ " <> intercalateT ", " (D.fromList (workerRetTypes w)) <> " }"

-- | The result pairs a function's worker returns: one when narrow.
feWidth :: FnEnv -> Int
feWidth fe
  | Just n <- feStatic fe = n
  | feNarrow fe = 1
  | otherwise = resultWidth

workerWidth :: Worker -> Int
workerWidth w
  | Just n <- wStatic w = n
  | wNarrow w = 1
  | otherwise = resultWidth

-- | Builds a worker's return value from a status and the result slots;
-- fewer slots than 'resultWidth' are padded with the first (a yield of one
-- ordinary value), so every pointer in it is a valid one.
packWorkerRet :: Int -> Text -> Deque (Pair Text Text) -> Gen Text
packWorkerRet w st vals = do
  r0 <- fresh "ret"
  emit (r0 <> " = insertvalue " <> workerRet w <> " undef, i64 " <> st <> ", 0")
  foldM slot r0 (zip [0 ..] (take w (D.toList (padResults vals))))
  where
    slot r (j, Pair u b) = do
      let (tu, tb) = (workerRetTypes w !! (1 + 2 * j), workerRetTypes w !! (2 + 2 * j))
      u' <- cast "i64" tu u
      b' <- cast "ptr" tb b
      r1 <- fresh "ret"
      emit (r1 <> " = insertvalue " <> workerRet w <> " " <> r <> ", " <> tu <> " " <> u' <> ", " <> tshow (1 + 2 * j))
      r2 <- fresh "ret"
      emit (r2 <> " = insertvalue " <> workerRet w <> " " <> r1 <> ", " <> tb <> " " <> b' <> ", " <> tshow (2 + 2 * j))
      pure r2
    cast from to v
      | from == to = pure v
      | from == "i64" = do
          d <- fresh "asd"
          emit (d <> " = bitcast i64 " <> v <> " to double")
          pure d
      | otherwise = do
          i <- fresh "asi"
          emit (i <> " = ptrtoint ptr " <> v <> " to i64")
          d <- fresh "asd"
          emit (d <> " = bitcast i64 " <> i <> " to double")
          pure d

-- | Result slots padded to 'resultWidth' with copies of the first: a yield
-- of one ordinary value under the wide convention. The interpreter leaves
-- the slots below the value as they are, since its stack only ever holds
-- closures; here every slot up to the frame depth must have been written,
-- because an exit writes the frame back from the allocas, and a copy is
-- the cheapest valid pointer to hand.
padResults :: Deque (Pair Text Text) -> Deque (Pair Text Text)
padResults vals = case vals of
  v :<| _ -> vals <> D.fromList (replicate (resultWidth - D.size vals) v)
  Empty -> vals

-- | Fills the slots below frame offset @k@, down to @k - w + 1@, with
-- copies of slot @k@ ('padResults' for a value already in its slot).
padBelow :: Int -> Int -> Gen ()
padBelow k w = when (w > 1) $ do
  u <- loadU k
  b <- loadB k
  forM_ [k - w + 1 .. k - 1] $ \j -> storeU j u >> storeB j b

-- | The status and the result slots of a worker's return value.
unpackWorkerRet :: Int -> Text -> Gen (Text, Deque (Pair Text Text))
unpackWorkerRet w r = do
  st <- fresh "st"
  emit (st <> " = extractvalue " <> workerRet w <> " " <> r <> ", 0")
  vals <- forM [0 .. w - 1] $ \j -> do
    let (tu, tb) = (workerRetTypes w !! (1 + 2 * j), workerRetTypes w !! (2 + 2 * j))
    u0 <- fresh "r.u"
    emit (u0 <> " = extractvalue " <> workerRet w <> " " <> r <> ", " <> tshow (1 + 2 * j))
    b0 <- fresh "r.b"
    emit (b0 <> " = extractvalue " <> workerRet w <> " " <> r <> ", " <> tshow (2 + 2 * j))
    u <-
      if tu == "i64"
        then pure u0
        else do
          i <- fresh "r.u"
          emit (i <> " = bitcast double " <> u0 <> " to i64")
          pure i
    b <-
      if tb == "ptr"
        then pure b0
        else do
          i <- fresh "r.bi"
          emit (i <> " = bitcast double " <> b0 <> " to i64")
          p <- fresh "r.b"
          emit (p <> " = inttoptr i64 " <> i <> " to ptr")
          pure p
    pure (Pair u b)
  pure (st, D.fromList vals)

-- | The status a worker returns to say "call this function for me, as a
-- tail call": its arguments are on the Unison stack above the worker's
-- frame base. A worker can't make the call itself, since the callee has
-- the uniform signature and a different return type; the wrapper at the
-- bottom makes it as a real tail call, and a worker that called this one
-- with a plain call makes it as a plain call.
statusTailCall :: Int
statusTailCall = -2

-- | Returns a status from the function being generated, in its own
-- return type.
retStatus :: FnEnv -> Text -> Gen ()
retStatus fe st
  | feWorker fe = do
      r <- fresh "ret"
      emit (r <> " = insertvalue " <> workerRet (feWidth fe) <> " undef, i64 " <> st <> ", 0")
      emit ("ret " <> workerRet (feWidth fe) <> " " <> r)
  | otherwise = emit ("ret i64 " <> st)

-- | Returns a status and one result slot from a worker.
retWorker :: FnEnv -> Text -> Text -> Text -> Gen ()
retWorker fe st u b = retWorkerSlots fe st (D.singleton (Pair u b))

-- | Returns a status and the result slots from a worker.
retWorkerSlots :: FnEnv -> Text -> Deque (Pair Text Text) -> Gen ()
retWorkerSlots fe st vals = do
  r <- packWorkerRet (feWidth fe) st vals
  emit ("ret " <> workerRet (feWidth fe) <> " " <> r)

-- | Raises the high-water mark of slots written to the boxed stack (for
-- marking its cards on return) to the given stack index.
markWritten :: Env -> Text -> Gen ()
markWritten env top = do
  maxA <- ctxField env oMaxSp
  old <- fresh "maxsp"
  emit (old <> " = load i64, ptr " <> maxA)
  gt <- fresh "maxsp.gt"
  emit (gt <> " = icmp sgt i64 " <> top <> ", " <> old)
  new <- fresh "maxsp"
  emit (new <> " = select i1 " <> gt <> ", i64 " <> top <> ", i64 " <> old)
  emit ("store i64 " <> new <> ", ptr " <> maxA)

-- | Whether the code builds anything in the heap itself.
allocates :: MSection -> Bool
allocates = anyInstr $ \case
  Pack _ ZArgs -> False
  Pack {} -> True
  Box _ -> True
  RecPack {} -> True
  RecSet {} -> True
  Prim2 REFW _ _ -> True
  ForeignCall _ MutableArray_write _ -> True
  RefCAS {} -> True
  -- the list helpers allocate, and charge the budget themselves
  Prim1 op _ -> op `elem` [VWLS, VWRS, FLTB, UCNS, USNC, ITOT, NTOT, FTOT, TTOI, TTON, TTOF, PAKT, UPKT, PAKB, UPKB, REFN, RRFC]
  Prim2 op _ _ -> op `elem` [CONS, SNOC, IDXS, CATS, TAKS, DRPS, SPLL, SPLR, CATT, TAKT, DRPT, CATB, TAKB, DRPB, IDXB, IXOT, IXOB]
  ForeignCall _ f _ -> f `elem` (textForeign <> bytesForeign) || isJust (arrayForeign f) || isJust (loopCon f)
  Seq _ -> True
  Name {} -> True
  _ -> False

-- | Whether the code makes a call that returns to it.
makesCalls :: MSection -> Bool
makesCalls = \case
  Let {} -> True
  Ins _ rest -> makesCalls rest
  Match _ br -> anyArm makesCalls br
  DMatch _ _ br -> anyArm makesCalls br
  NMatch _ _ br -> anyArm makesCalls br
  _ -> False

-- | Whether the code makes a call in tail position (which on Windows may
-- use C stack, see 'workerTail').
makesTailCalls :: MSection -> Bool
makesTailCalls = \case
  Call {} -> True
  App {} -> True
  Let b _ _ body _ -> makesTailCalls b || makesTailCalls body
  Ins _ rest -> makesTailCalls rest
  Match _ br -> anyArm makesTailCalls br
  DMatch _ _ br -> anyArm makesTailCalls br
  NMatch _ _ br -> anyArm makesTailCalls br
  _ -> False

anyInstr :: (GInstr (RComb Val) -> Bool) -> MSection -> Bool
anyInstr p = go
  where
    go = \case
      Ins i rest -> p i || go rest
      Let b _ _ body _ -> go b || go body
      Match _ br -> anyArm go br
      DMatch _ _ br -> anyArm go br
      NMatch _ _ br -> anyArm go br
      _ -> False

anyArm :: (MSection -> Bool) -> GBranch (RComb Val) -> Bool
anyArm p = \case
  Test1 _ (Arm _ a) d -> p a || p d
  Test2 _ (Arm _ a) _ (Arm _ b) d -> p a || p b || p d
  TestW d m -> p d || any (p . armSection . snd) (EC.mapToList m)
  TestT d m -> p d || any p (Map.elems m)
  TestY d m -> p d || any p (Map.elems m)

-- | Whether a combinator can have a worker: every return it makes itself
-- yields exactly one value. (Its tail calls return whatever their callees
-- do; a caller that expects one value from this function gets one.) This
-- is a first sieve: how many values a @Yield (VArgV i)@ returns depends on
-- the frame depth, which only generating the code finds out, and
-- generating a worker fails if it turns out not to be one.
workerShape :: MSection -> Bool
workerShape = \case
  Yield args -> case args of
    VArg1 _ -> True
    VArgV _ -> True
    VArgR _ l -> wideOn && l == wideWidth
    _ -> False
  Ins _ rest -> workerShape rest
  Match _ br -> branches br
  DMatch _ _ br -> branches br
  NMatch _ _ br -> branches br
  Let _ _ _ body _ -> workerShape body
  -- calls, and whatever exits
  _ -> True
  where
    branches = \case
      Test1 _ (Arm _ a) d -> workerShape a && workerShape d
      Test2 _ (Arm _ a) _ (Arm _ b) d -> workerShape a && workerShape b && workerShape d
      TestW d m -> workerShape d && all (workerShape . armSection . snd) (EC.mapToList m)
      TestT d m -> workerShape d && all workerShape (Map.elems m)
      TestY d m -> workerShape d && all workerShape (Map.elems m)

-- | The width of a product-return worker (Unison.Runtime.MCode.Explode):
-- every return it makes itself yields the same several values, the
-- product's leaves. Nothing for any other code.
staticWidth :: MSection -> Maybe Int
staticWidth sect = case go sect of
  ws@(Just n : _) | n >= 2, all (== Just n) ws -> Just n
  _ -> Nothing
  where
    go = \case
      Yield args -> case args of
        VArg2 _ _ -> [Just 2]
        VArgN as -> [Just (length (primArrayToList as))]
        _ -> [Nothing]
      Ins _ rest -> go rest
      Match _ br -> branches br
      DMatch _ _ br -> branches br
      NMatch _ _ br -> branches br
      Let _ _ _ body _ -> go body
      _ -> []
    branches = \case
      Test1 _ (Arm _ a) d -> go a ++ go d
      Test2 _ (Arm _ a) _ (Arm _ b) d -> go a ++ go b ++ go d
      TestW d m -> go d ++ concatMap (go . armSection . snd) (EC.mapToList m)
      TestT d m -> go d ++ concatMap go (Map.elems m)
      TestY d m -> go d ++ concatMap go (Map.elems m)

-- ---------------------------------------------------------------------------
-- Functions

-- | Compiles one combinator, or says why it can't be.
genFunction :: Env -> Text -> CombIx -> Int -> Int -> MSection -> Ptr NativeCell -> Either Text Function
genFunction env name cix arity frameSize body cell =
  runFunction env name cix arity frameSize cell (Just "head") 0 (Map.member cell (envWorkers env)) body

-- | Generates a re-entry function that was left for later.
genDeferred :: Env -> Deferred -> Either Text Function
genDeferred env d = runFunction env (dName d) (dCix d) (dLoaded d) (dFrameSize d) (dCell d) Nothing (dBase d) False (dBody d)

runFunction :: Env -> Text -> CombIx -> Int -> Int -> Ptr NativeCell -> Maybe Text -> Int -> Bool -> MSection -> Either Text Function
runFunction env name cix arity frameSize cell headL base worker body =
  let -- a worker whose callers call a fast entry is itself named apart
      fast = worker && freePath body
      sym
        | fast = name <> "_wf"
        | worker = workerName name
        | otherwise = name
      narrow = worker && maybe False wNarrow (Map.lookup cell (envWorkers env))
      static = if worker then Map.lookup cell (envWorkers env) >>= wStatic else Nothing
      fe = FnEnv env name cix arity frameSize cell headL base "%tag.char" "%tag.float" "%tag.int" "%tag.nat" D.empty worker narrow static Nothing sym (envInternal env) Nothing
      gs0 = initialState arity (envCells env) (envKnown env) worker
      -- a worker comes with the function the cell points to, the wrapper,
      -- and maybe with a fast entry
      !(Pair text extra, gs) = flip runState gs0 $ do
        t <- genFunctionText fe body
        f <- if fast then D.singleton <$> genFastEntry fe {feFast = Just sym, feSym = workerName name, feHead = Nothing} body else pure D.empty
        w <- if worker then D.singleton <$> genWrapper fe body else pure D.empty
        x <- if exported then D.singleton <$> genRegisterEntry fe else pure D.empty
        pure (Pair t (f <> w <> x))
      -- a private copy is not installed, so it has no register entry, and
      -- a product-return worker's width is its own
      exported = worker && not (envInternal env) && isNothing static
   in case gsFailed gs of
        _ | gsNotWorker gs -> Left "a worker would return other than one value"
        Just why -> Left why
        Nothing ->
          Right $!
            Function
              name
              (unlinesT (text <| (extra <> gsAuxText gs)))
              (gsExits gs)
              (gsFrames gs)
              cell
              (if exported then Just (registerEntryName name) else Nothing)
              (gsAuxCells gs)
              (gsDeferred gs)
              (gsAuxMemo gs)
              (gsNotes gs)

-- | The text of one LLVM function for @body@, generated in the current
-- state (which must hold no blocks yet). Its exits and frames join the
-- state's lists.
genFunctionText :: FnEnv -> MSection -> Gen Text
genFunctionText fe body = do
  let env = feEnv fe
      arity = feArity fe
  growIx <- gets gsNExits
  case feFast fe of
    Nothing -> genHead fe body
    Just _ -> genSection fe arity body
  startBlock "unreachable"
  flushShared
  flushChain fe
  gs <- get
  let block (Pair l is)
        | l == "unreachable" = D.empty
        | otherwise = (l <> ":") <| fmap ("  " <>) is
      -- the wrapper (or the uniform return) stores the result slots above
      -- the frame base after the body ran, so they are ensured here too
      maxK = maximum [gsMaxK gs, arity + feFrameSize fe, feBase fe + max resultWidth (feWidth fe)]
      entry = entryBlock env (feWorker fe) (feFast fe == Nothing) arity (feBase fe) maxK (gsMaxPool gs) (gsMaxExitArgs gs) (not (Map.null (gsChain gs))) (gsUsesWitness gs)
      -- the grow exit, the first this function added, asks for what the
      -- entry check demanded
      fixGrow e
        | GrowStack _ c <- e = GrowStack (maxK - arity) c
        | otherwise = e
  modify' $ \s -> case D.splitAt growIx (gsExits s) of
    (before, e :<| after) -> s {gsExits = (before |> fixGrow e) >< after}
    _ -> s
  let header
        | feWorker fe =
            "define internal "
              <> workerCC
              <> " "
              <> workerRet (feWidth fe)
              <> " @"
              <> feSym fe
              <> "(ptr %ctx, i64 %fp.in"
              <> workerParams env arity
              <> ") {"
        | otherwise = "define " <> (if feInternal fe then "internal " else "") <> "i64 @" <> feSym fe <> "(ptr %ctx, i64 %ap, i64 %fp.in, i64 %sp) {"
  pure . unlinesT $
    gsDescText gs <> (header <| entry) <> foldMap block (gsBlocks gs) |> "}"

-- | Generates a worker's fast entry (see 'feFast') as a function of its
-- own. Its exits (there are none that can be taken) join the function's.
genFastEntry :: FnEnv -> MSection -> Gen Text
genFastEntry fe body = do
  s <- get
  let gs0 = s {gsFresh = 0, gsBlocks = D.empty, gsCur = Pair "head" D.empty, gsMaxK = feArity fe, gsKinds = IM.empty, gsPlain = IS.empty, gsUsesWitness = False, gsCaptured = Nothing, gsMaxPool = -1, gsMaxExitArgs = 0, gsShared = Map.empty, gsDescs = Map.empty, gsDescText = D.empty, gsChain = Map.empty}
      !(text, gs) = runState (genFunctionText fe body) gs0
  put
    s
      { gsExits = gsExits gs,
        gsNExits = gsNExits gs,
        gsFrames = gsFrames gs,
        gsNFrames = gsNFrames gs,
        gsNotes = gsNotes gs,
        gsFailed = maybe (gsFailed gs) Just (gsFailed s),
        gsNotWorker = gsNotWorker s || gsNotWorker gs
      }
  pure text

-- | Whether some path through the code returns without needing anything
-- checked: only instructions that can't exit, branches on words, and a
-- return. (Statically a match on a data value counts; whether it really
-- is a match on a boolean still in a register is known when the code is
-- generated, see 'checkFree'.)
freePath :: MSection -> Bool
freePath = \case
  Yield _ -> True
  Ins i rest -> exitFree i && freePath rest
  Match _ br -> plainBranch br && anyArm freePath br
  NMatch _ _ br -> plainBranch br && anyArm freePath br
  DMatch _ _ br -> plainBranch br && anyArm freePath br
  _ -> False

-- | Instructions whose native code has no exit.
exitFree :: GInstr (RComb Val) -> Bool
exitFree = \case
  Lit l -> litSupported l
  Prim1 op _ -> op `elem` [DECI, DECN, INCI, INCN, NEGI, COMN, COMI, TRNC, SGNI, LZRO, TZRO, POPC]
  Prim2 op _ _ ->
    op
      `elem` [ ADDI,
               SUBI,
               MULI,
               EQLI,
               NEQI,
               LEQI,
               LESI,
               ANDI,
               IORI,
               XORI,
               ADDN,
               SUBN,
               MULN,
               EQLN,
               NEQN,
               LEQN,
               LESN,
               ANDN,
               IORN,
               XORN,
               DRPN
             ]
  _ -> False

plainBranch :: GBranch (RComb Val) -> Bool
plainBranch = \case
  Test1 {} -> True
  Test2 {} -> True
  TestW {} -> True
  _ -> False

-- | Whether the code for this node, at this depth, can run before the
-- function's entry checks (see 'feFast').
checkFree :: Int -> MSection -> Gen Bool
checkFree d = \case
  Yield _ -> pure True
  Ins i _ -> pure (exitFree i)
  Match _ br -> pure (plainBranch br)
  NMatch _ _ br -> pure (plainBranch br)
  -- a boolean still in a register: one branch, no closure to look at
  DMatch _ i br -> do
    kind <- slotKind (d - i)
    pure (kind /= Nothing && plainBranch br)
  _ -> pure False

-- | The symbol of a function's worker.
workerName :: Text -> Text
workerName name = name <> "_w"

-- | The function a worker's cell points to. It has the uniform signature:
-- it loads the arguments from the Unison stack, calls the worker, and on
-- OK stores the result and the stack pointers as a @Yield@ does. If the
-- worker asks for a tail call it makes it; any other status is an exit
-- the worker has already prepared, and is passed on.
--
-- Pending arguments (an over-application: @ap@ differs from @fp@) are the
-- interpreter's business when the function returns, so the wrapper hands
-- such a call to the interpreter straight away, and workers never see one.
genWrapper :: FnEnv -> MSection -> Gen Text
genWrapper fe body = do
  let env = feEnv fe
      name = feName fe
      arity = feArity fe
      wd = feWidth fe
      -- the slots stored: the result width, or a product-return worker's
      stored = fromMaybe resultWidth (feStatic fe)
      (wRegArgs, wCtxArgs) = splitArgs env [1 .. arity]
      field reg f = reg <> " = getelementptr i8, ptr %ctx, i64 " <> tshow (f (envCtx env))
      indent = fmap ("  " <>)
      lines = D.fromList
  -- the exit for pending arguments: the interpreter resumes at the top
  pendingIx <- addExit env (Resume (feCix fe) body)
  pure . unlinesT $
    lines
      [ "define " <> (if feInternal fe then "internal " else "") <> "i64 @" <> name <> "(ptr %ctx, i64 %ap, i64 %fp.in, i64 %sp) {",
        "  %pending = icmp ne i64 %ap, %fp.in",
        "  br i1 %pending, label %pending.exit, label %enter" <> unlikely,
        "enter:"
      ]
      <> indent
        ( lines
            [ field "%ustk.a" oUstk,
              "%ustk = load ptr, ptr %ustk.a",
              field "%bstk.a" oBstk,
              "%bstk = load ptr, ptr %bstk.a"
            ]
            <> foldMap
              ( \k' ->
                  let k = tshow k'
                   in lines
                        [ "%ix" <> k <> " = add i64 %fp.in, " <> k,
                          "%u" <> k <> ".a = getelementptr i64, ptr %ustk, i64 %ix" <> k,
                          "%u" <> k <> " = load i64, ptr %u" <> k <> ".a",
                          "%b" <> k <> ".a = getelementptr ptr, ptr %bstk, i64 %ix" <> k,
                          "%b" <> k <> " = load ptr, ptr %b" <> k <> ".a"
                        ]
              )
              [1 .. arity]
            <> lines (concatMap (\(off, k) -> ctxArgStore ("%wa" <> tshow k) (off, Pair ("%u" <> tshow k) ("%b" <> tshow k))) wCtxArgs)
            <> lines
              [ "%r = call "
                  <> workerCC
                  <> " "
                  <> workerRet wd
                  <> " @"
                  <> workerName name
                  <> "(ptr %ctx, i64 %fp.in"
                  <> foldMap (\k -> ", i64 %u" <> tshow k <> ", ptr %b" <> tshow k) wRegArgs
                  <> ")",
                "%st = extractvalue " <> workerRet wd <> " %r, 0",
                "%r.u = extractvalue " <> workerRet wd <> " %r, 1",
                "%r.b = extractvalue " <> workerRet wd <> " %r, 2",
                "switch i64 %st, label %exit [ i64 0, label %ok  i64 " <> tshow statusTailCall <> ", label %tail ]"
              ]
        )
      <> lines ["ok:"]
      <> indent
        ( -- the worker may have run native code that moved nothing, but
          -- the stacks' addresses are the same for the whole native run.
          -- The result slots go above the frame base, the value slot on
          -- top (a wide result's field pairs may have travelled as doubles);
          -- a narrow worker's one pair fills every slot
          foldMap
            ( \j ->
                let k = tshow (stored - j)
                    j' = min j (wd - 1)
                    (tu, tb) = (workerRetTypes wd !! (1 + 2 * j'), workerRetTypes wd !! (2 + 2 * j'))
                    uv = "%r.u" <> tshow j
                    bv = "%r.b" <> tshow j
                 in lines
                      ( [ "%res" <> k <> " = add i64 %fp.in, " <> k,
                          uv <> ".x = extractvalue " <> workerRet wd <> " %r, " <> tshow (1 + 2 * j'),
                          bv <> ".x = extractvalue " <> workerRet wd <> " %r, " <> tshow (2 + 2 * j')
                        ]
                          ++ (if tu == "i64" then [uv <> " = add i64 " <> uv <> ".x, 0"] else [uv <> " = bitcast double " <> uv <> ".x to i64"])
                          ++ (if tb == "ptr" then [bv <> " = getelementptr i8, ptr " <> bv <> ".x, i64 0"] else [bv <> ".i = bitcast double " <> bv <> ".x to i64", bv <> " = inttoptr i64 " <> bv <> ".i to ptr"])
                          ++ [ "%res" <> k <> ".u = getelementptr i64, ptr %ustk, i64 %res" <> k,
                               "store i64 " <> uv <> ", ptr %res" <> k <> ".u",
                               "%res" <> k <> ".b = getelementptr ptr, ptr %bstk, i64 %res" <> k,
                               "store ptr " <> bv <> ", ptr %res" <> k <> ".b"
                             ]
                      )
            )
            [0 .. stored - 1]
            <> lines
              [ "%res = add i64 %fp.in, " <> tshow stored,
                field "%ap.a" oAp,
                "store i64 %ap, ptr %ap.a",
                field "%fp.a" oFp,
                "store i64 %ap, ptr %fp.a",
                field "%sp.a" oSp,
                "store i64 %res, ptr %sp.a",
                field "%maxsp.a" oMaxSp,
                "%maxsp.old = load i64, ptr %maxsp.a",
                "%maxsp.gt = icmp sgt i64 %res, %maxsp.old",
                "%maxsp.new = select i1 %maxsp.gt, i64 %res, i64 %maxsp.old",
                "store i64 %maxsp.new, ptr %maxsp.a",
                "ret i64 0"
              ]
        )
      <> lines ["tail:"]
      <> indent
        ( lines
            [ "%fn = inttoptr i64 %r.u to ptr",
              "%top = ptrtoint ptr %r.b to i64",
              "%t = musttail call i64 %fn(ptr %ctx, i64 %ap, i64 %fp.in, i64 %top)",
              "ret i64 %t"
            ]
        )
      <> lines ["exit:", "  ret i64 %st"]
      -- the frame is as the caller left it: only the stack pointers go back
      <> lines ["pending.exit:"]
      <> indent
        ( lines
            [ field "%p.ap.a" oAp,
              "store i64 %ap, ptr %p.ap.a",
              field "%p.fp.a" oFp,
              "store i64 %fp.in, ptr %p.fp.a",
              field "%p.sp.a" oSp,
              "store i64 %sp, ptr %p.sp.a",
              "ret i64 " <> exitRef pendingIx
            ]
        )
      <> lines ["}"]

-- | The register entry of a function: the function native code in other
-- modules calls through the cell's second word, with the worker's
-- signature at the module-independent width ('resultWidth'), so that
-- every module agrees on it for a given arity. For a worker of that width
-- it is a jump to the worker; for a narrow worker it calls the worker and
-- pads its one result pair to the width, as the wrapper does without the
-- stack. See design.md, "The register entry".
genRegisterEntry :: FnEnv -> Gen Text
genRegisterEntry fe = do
  let name = feName fe
      arity = feArity fe
      wd = feWidth fe
      -- the pairs that travel in the context stay there for the worker
      params = "(ptr %ctx, i64 %fp.in" <> workerParams (feEnv fe) arity <> ")"
      header = "define " <> workerCC <> " " <> workerRet resultWidth <> " @" <> registerEntryName name <> params <> " {"
      callee = workerCC <> " " <> workerRet wd <> " @" <> workerName name <> params
      -- a narrow worker's pair goes in every result slot; a field slot
      -- travels as a double on x86-64
      slot j =
        let (tu, tb) = (workerRetTypes resultWidth !! (1 + 2 * j), workerRetTypes resultWidth !! (2 + 2 * j))
            k = tshow j
            prev = if j == 0 then "%r0" else "%r" <> tshow j
         in [ "%u" <> k <> " = " <> (if tu == "i64" then "add i64 %r.u, 0" else "bitcast i64 %r.u to double"),
              "%b" <> k <> " = " <> (if tb == "ptr" then "getelementptr i8, ptr %r.b, i64 0" else "bitcast i64 %r.bi to double"),
              "%r" <> k <> ".u = insertvalue " <> workerRet resultWidth <> " " <> prev <> ", " <> tu <> " %u" <> k <> ", " <> tshow (1 + 2 * j),
              "%r" <> tshow (j + 1) <> " = insertvalue " <> workerRet resultWidth <> " %r" <> k <> ".u, " <> tb <> " %b" <> k <> ", " <> tshow (2 + 2 * j)
            ]
  pure . unlinesT . D.fromList $
    if wd == resultWidth
      then [header, "  %r = " <> workerTail <> " " <> callee, "  ret " <> workerRet resultWidth <> " %r", "}"]
      else
        [ header,
          "  %r = call " <> callee,
          "  %st = extractvalue " <> workerRet wd <> " %r, 0",
          "  %r.u = extractvalue " <> workerRet wd <> " %r, 1",
          "  %r.b = extractvalue " <> workerRet wd <> " %r, 2",
          "  %r.bi = ptrtoint ptr %r.b to i64",
          "  %r0 = insertvalue " <> workerRet resultWidth <> " undef, i64 %st, 0"
        ]
          ++ map ("  " <>) (concatMap slot [0 .. resultWidth - 1])
          ++ ["  ret " <> workerRet resultWidth <> " %r" <> tshow resultWidth, "}"]

registerEntryName :: Text -> Text
registerEntryName name = name <> "_x"

-- | Generates an auxiliary function in this module: the code for @body@
-- starting at depth @loaded@ (that many slots are on the stack), entered
-- by the interpreter with its frame pointer at frame offset @base@. Gives
-- its name and cell, or Nothing if it can't be compiled or there are no
-- cells left. Its exits and frames join this module's tables.
--
-- When @later@ is set and the module is generated lazily, the function
-- only gets its name and cell, and a 'Deferred' to generate it from when
-- the interpreter has found the cell empty often enough.
genAuxFunction :: Bool -> FnEnv -> Int -> Int -> MSection -> Gen (Maybe (Pair Text (Ptr NativeCell)))
genAuxFunction later fe loaded base body = do
  s <- get
  let key = (void body, loaded, base)
  case (Map.lookup key (gsAuxMemo s), takeCell (gsCells s)) of
    (Just known, _) -> pure (Just known)
    (_, Nothing) -> pure Nothing
    (_, Just (Pair cell cells))
      | later && envLazy (feEnv fe) -> do
          let name = feName fe <> "_r" <> tshow (gsNAux s)
              known = Pair name cell
          put
            s
              { gsCells = cells,
                gsNAux = gsNAux s + 1,
                gsDeferred = gsDeferred s |> Deferred name (feCix fe) loaded (feFrameSize fe) base body cell,
                gsAuxMemo = Map.insert key known (gsAuxMemo s)
              }
          pure (Just known)
    (_, Just (Pair cell cells)) -> do
      let name = feName fe <> "_r" <> tshow (gsNAux s)
          known = Pair name cell
          -- (an environment switch in force at the exit this re-enters after has become a Local frame in K)
          fe' = fe {feName = name, feArity = loaded, feCell = cell, feHead = Nothing, feBase = base, feEnclosing = D.empty, feWorker = False, feFast = Nothing, feSym = name, feInternal = False, feLocal = Nothing}
          gs0 = s {gsFresh = 0, gsBlocks = D.empty, gsCur = Pair "head" D.empty, gsMaxK = loaded, gsKinds = IM.empty, gsPlain = IS.empty, gsUsesWitness = False, gsFailed = Nothing, gsCells = cells, gsNAux = gsNAux s + 1, gsCaptured = Nothing, gsMaxPool = -1, gsMaxExitArgs = 0, gsWorker = False, gsShared = Map.empty, gsDescs = Map.empty, gsDescText = D.empty, gsChain = Map.empty}
          !(text, gs) = runState (genFunctionText fe' body) gs0
      case gsFailed gs of
        Just why -> put s {gsNotes = gsNotes gs |> (name <> ": " <> why)} >> pure Nothing
        Nothing -> do
          put
            s
              { gsNotes = gsNotes gs,
                gsExits = gsExits gs,
                gsNExits = gsNExits gs,
                gsFrames = gsFrames gs,
                gsNFrames = gsNFrames gs,
                gsAuxText = gsAuxText gs |> text,
                gsAuxCells = gsAuxCells gs |> known,
                gsNAux = gsNAux gs,
                gsCells = gsCells gs,
                gsDeferred = gsDeferred gs,
                gsAuxMemo = Map.insert key known (gsAuxMemo gs)
              }
          pure (Just known)

-- | Whether a @Let@ binding is generated inline: its first node must be
-- one the generator has code for. A binding that would exit straight away
-- is better left to the interpreter along with its @Let@, which saves the
-- binding's frame record. (Whether a whole function is worth compiling is
-- decided before this, in JIT.Estimate.)
startsSupported :: Switches -> MSection -> Bool
startsSupported sw = \case
  Ins i rest -> instrNativeIn sw i rest || callOutWorthwhile i rest
  Match {} -> True
  DMatch {} -> True
  NMatch {} -> True
  RMatch {} -> swRequests sw
  Call {} -> True
  App _ (MCode.Env _ _) _ -> True
  App _ (Stk _) _ -> True
  App _ (Dyn _) _ -> swRequests sw
  Yield {} -> True
  Let b _ _ _ _ -> startsSupported sw b
  _ -> False

-- | Whether an instruction the generator can't compile can be a call-out
-- with native code after it.
callOutWorthwhile :: GInstr (RComb Val) -> MSection -> Bool
callOutWorthwhile i rest = case (pushCount i, rest) of
  (Just _, Yield (VArgV _)) -> False
  (Just _, _) -> True
  _ -> False

-- | The entry block: allocas, addresses from @Ctx@, argument loads, the
-- stack check, then a branch to the loop head. @maxK@ is the highest
-- frame offset the function touches, which is at least the frame size and
-- covers the arguments of every call it makes.
entryBlock :: Env -> Bool -> Bool -> Int -> Int -> Int -> Int -> Int -> Bool -> Bool -> Deque Text
entryBlock env worker checks arity base maxK maxPool maxExitArgs chained witnesses =
  fmap ("  " <>) $
    -- %fp is the combinator's frame pointer, %fpb the interpreter's (the
    -- one passed in); they differ by the frame base
    lines
      [ "%fp = sub i64 %fp.in, " <> tshow base,
        "%fpb = add i64 %fp, " <> tshow base
      ]
      -- A worker isn't passed the stack pointer: its arguments, were they
      -- on the stack, would end there. Nor is it passed @ap@: a worker
      -- never has pending arguments (its wrapper sees to that, and native
      -- callers don't pass any), so @ap@ is the frame pointer.
      <> (if worker then lines ["%sp = add i64 %fp.in, " <> tshow arity, "%ap = add i64 %fp.in, 0"] else D.empty)
      -- the arguments that came through the context ('passArgs'), before
      -- anything else can use it
      <> ( if worker
             then
               foldMap
                 ( \(off, k') ->
                     let k = tshow (k' :: Int)
                      in lines
                           [ "%a.u" <> k <> ".a = getelementptr i8, ptr %ctx, i64 " <> tshow off,
                             "%a.u" <> k <> " = load i64, ptr %a.u" <> k <> ".a",
                             "%a.b" <> k <> ".a = getelementptr i8, ptr %ctx, i64 " <> tshow (off + 8),
                             "%a.b" <> k <> " = load ptr, ptr %a.b" <> k <> ".a"
                           ]
                 )
                 (snd (splitArgs env [1 .. arity]))
             else D.empty
         )
      <> each [1 .. maxK] (\k -> lines ["%u" <> tshow k <> " = alloca i64"])
      <> each [1 .. maxK] (\k -> lines ["%b" <> tshow k <> " = alloca ptr"])
      -- the argument block of the write-back calls ('joinCall'), sized for
      -- the site that passes the most; absent only when there is no such
      -- call (every call claims at least one word)
      <> (if maxExitArgs > 0 then lines ["%xargs = alloca [" <> tshow maxExitArgs <> " x i64]"] else D.empty)
      -- what a site of 'joinChain' asks of the block that makes the call
      <> (if chained then lines ["%xdesc = alloca ptr", "%xstatus = alloca i64"] else D.empty)
      <> each [0 .. maxK] (\k -> lines ["%fpk" <> tshow k <> " = add i64 %fp, " <> tshow k])
      <> lines
        [ (if worker then ctxAddr else ctxLoad "ptr") "%ustk" oUstk,
          (if worker then ctxAddr else ctxLoad "ptr") "%bstk" oBstk,
          ctxLoad "ptr" "%pool" oPool,
          ctxLoad "ptr" "%hplim.p" oHplim,
          ctxLoad "i64" "%stack.size" oStackSize
        ]
      <> poolLoad "%tag.char" poolIndexCharTag
      <> poolLoad "%tag.float" poolIndexFloatTag
      <> poolLoad "%tag.int" poolIndexIntTag
      <> poolLoad "%tag.nat" poolIndexNatTag
      <> (if witnesses then foldMap (\k -> poolLoad ("%witness" <> tshow k) (poolIndexWitness k)) [0 .. wideK] else D.empty)
      <> each
        [1 .. arity]
        ( \k' ->
            let k = tshow k'
             in if worker
                  then
                    lines
                      [ "store i64 %a.u" <> k <> ", ptr %u" <> k,
                        "store ptr %a.b" <> k <> ", ptr %b" <> k
                      ]
                  else
                    lines
                      [ "%arg.u" <> k <> ".a = getelementptr i64, ptr %ustk, i64 %fpk" <> k,
                        "%arg.u" <> k <> " = load i64, ptr %arg.u" <> k <> ".a",
                        "store i64 %arg.u" <> k <> ", ptr %u" <> k,
                        "%arg.b" <> k <> ".a = getelementptr ptr, ptr %bstk, i64 %fpk" <> k,
                        "%arg.b" <> k <> " = load ptr, ptr %arg.b" <> k <> ".a",
                        "store ptr %arg.b" <> k <> ", ptr %b" <> k
                      ]
        )
      -- the high-water mark of slots this function may write, for marking
      -- bstk on return. A worker writes the stack only where it exits or
      -- calls through the stack, and raises the mark there.
      <> ( if worker
             then D.empty
             else
               lines
                 [ "%maxsp.a = getelementptr i8, ptr %ctx, i64 " <> tshow (oMaxSp (envCtx env)),
                   "%maxsp.old = load i64, ptr %maxsp.a",
                   "%maxsp.gt = icmp sgt i64 %fpk" <> tshow maxK <> ", %maxsp.old",
                   "%maxsp.new = select i1 %maxsp.gt, i64 %fpk" <> tshow maxK <> ", i64 %maxsp.old",
                   "store i64 %maxsp.new, ptr %maxsp.a"
                 ]
         )
      -- and the low-water mark: a function re-entered inside an inline
      -- binding has its frame below the one it was entered with (the frame
      -- base), and writes the enclosing function's slots from %fp + 1,
      -- which the marking on return would otherwise start above
      <> ( if worker || base == 0
             then D.empty
             else
               lines
                 [ "%minsp.a = getelementptr i8, ptr %ctx, i64 " <> tshow (oMinSp (envCtx env)),
                   "%minsp.old = load i64, ptr %minsp.a",
                   "%minsp.fp1 = add i64 %fp, 1",
                   "%minsp.lt = icmp slt i64 %minsp.fp1, %minsp.old",
                   "%minsp.new = select i1 %minsp.lt, i64 %minsp.fp1, i64 %minsp.old",
                   "store i64 %minsp.new, ptr %minsp.a"
                 ]
         )
      -- A constant past the pool's first array may not be in the array this
      -- run was entered with, if this function was installed after the run
      -- began (see Pool). Then exit, to be entered again with the current one.
      <> ( if maxPool < envPoolStable env || not checks
             then D.empty
             else
               lines
                 [ "%pool.n.a = getelementptr i64, ptr %pool, i64 " <> tshow (rPtrsCount (envRts env) - rPtrsHeader (envRts env)),
                   "%pool.n = load i64, ptr %pool.n.a",
                   "%pool.ok = icmp ugt i64 %pool.n, " <> tshow maxPool,
                   "br i1 %pool.ok, label %entry.room, label %stale" <> likely,
                   "entry.room:"
                 ]
         )
      -- the interpreter's check: sp + size + 1 < stack size, else grow
      <> ( if checks
             then
               lines
                 [ "%need = add i64 %sp, " <> tshow (maxK - arity + 1),
                   "%room = icmp slt i64 %need, %stack.size",
                   "br i1 %room, label %head, label %grow" <> likely
                 ]
             else lines ["br label %head"]
         )
  where
    lines = D.fromList
    each ks f = foldMap f (ks :: [Int])
    ctxAddr name f = name <> ".a = getelementptr i8, ptr %ctx, i64 " <> tshow (f (envCtx env))
    ctxLoad ty name f =
      name <> ".a = getelementptr i8, ptr %ctx, i64 " <> tshow (f (envCtx env)) <> "\n  " <> name <> " = load " <> ty <> ", ptr " <> name <> ".a"
    poolLoad name ix =
      lines
        [ name <> ".a = getelementptr ptr, ptr %pool, i64 " <> tshow ix,
          name <> " = load ptr, ptr " <> name <> ".a"
        ]

-- | The loop head: the high-water mark, the poll, then the body.
genHead :: FnEnv -> MSection -> Gen ()
genHead fe body = do
  let env = feEnv fe
      d = feArity fe
  -- the entry block's stack check branches to %grow when the frame doesn't
  -- fit; the size asked for is fixed up in genFunction once it is known
  _ <- exitBlockNamed "grow" fe d (GrowStack (feFrameSize fe) (feCell fe))
  -- likewise for the entry block's check of the constant pool
  _ <- exitBlockNamed "stale" fe d (Named "stale constant pool" (Reenter (feCell fe)))
  -- poll
  -- The load is volatile: another thread sets HpLim, and without volatile
  -- LLVM would hoist the load out of the loop and the poll would never fire.
  hp <- fresh "hplim"
  emit (hp <> " = load volatile ptr, ptr %hplim.p")
  stopHp <- fresh "stop"
  emit (stopHp <> " = icmp eq ptr " <> hp <> ", null")
  -- The allocation budget: exhausted once the bump pointer has passed its
  -- end. Only code that allocates needs to look (a callee that allocates
  -- looks itself).
  stopAlloc <-
    if allocates body
      then do
        hpA <- ctxField env oHp
        hp <- fresh "hp"
        emit (hp <> " = load ptr, ptr " <> hpA)
        endA <- ctxField env oBudgetEnd
        end <- fresh "budget.end"
        emit (end <> " = load ptr, ptr " <> endA)
        over <- fresh "over"
        emit (over <> " = icmp ugt ptr " <> hp <> ", " <> end)
        stop <- fresh "stop"
        emit (stop <> " = or i1 " <> stopHp <> ", " <> over)
        pure stop
      else pure stopHp
  -- A worker that makes calls checks the C stack here, once, instead of
  -- before each call. If the budget for native calls is used up, it goes
  -- back to the trampoline (its callers unwinding as for any exit) and is
  -- entered again at the bottom of the C stack; if that gets nowhere, which
  -- it does when the function's own frame is deeper than the budget (the
  -- stress mode's 4 KB, 2026-10-28), the trampoline interprets the call
  -- ('Retry'). On Windows a tail call can be an ordinary call
  -- ('workerTail'), so a worker that makes tail calls checks too.
  when (feWorker fe && (makesCalls body || (os == "mingw32" && makesTailCalls body))) $ do
    csp <- fresh "csp"
    emit (csp <> " = call ptr @llvm.stacksave.p0()")
    cspi <- fresh "csp"
    emit (cspi <> " = ptrtoint ptr " <> csp <> " to i64")
    lim <- ctxField env oCStackLimit
    limv <- fresh "lim"
    emit (limv <> " = load i64, ptr " <> lim)
    deep <- fresh "deep"
    emit (deep <> " = icmp ult i64 " <> cspi <> ", " <> limv)
    retry <- exitBlock fe d (Named "C stack" (Retry (feCell fe) (feCix fe) body))
    shallow <- freshLabel "shallow"
    emit ("br i1 " <> deep <> ", label %" <> retry <> ", label %" <> shallow <> unlikely)
    startBlock shallow
  let stop = stopAlloc
  reenter <- exitBlock fe d (Named "entry poll" (Reenter (feCell fe)))
  bodyLabel <- freshLabel "body"
  when (envStressPoll env) $ do
    left <- ctxField env oStressPollLeft
    n <- fresh "left"
    emit (n <> " = load i64, ptr " <> left)
    n' <- fresh "left"
    emit (n' <> " = sub i64 " <> n <> ", 1")
    fire <- fresh "fire"
    emit (fire <> " = icmp sle i64 " <> n' <> ", 0")
    every <- ctxField env oStressPoll
    ev <- fresh "every"
    emit (ev <> " = load i64, ptr " <> every)
    reset <- fresh "reset"
    emit (reset <> " = select i1 " <> fire <> ", i64 " <> ev <> ", i64 " <> n')
    emit ("store i64 " <> reset <> ", ptr " <> left)
    stop' <- fresh "stop"
    emit (stop' <> " = or i1 " <> stop <> ", " <> fire)
    emit ("br i1 " <> stop' <> ", label %" <> reenter <> ", label %" <> bodyLabel <> unlikely)
  unless (envStressPoll env) $
    emit ("br i1 " <> stop <> ", label %" <> reenter <> ", label %" <> bodyLabel <> unlikely)
  startBlock bodyLabel
  genSection fe d body

-- | Generates a section at frame depth @d@. Every path ends in a terminator.
genSection :: FnEnv -> Int -> MSection -> Gen ()
genSection fe d sect = case feFast fe of
  Nothing -> genSectionFull fe d sect
  -- the fast entry: what can run unchecked runs here, and anything else
  -- is the full worker's, called with the arguments this was called with
  Just full -> do
    free <- checkFree d sect
    if free then genSectionFull fe d sect else tailToFull fe full

genSectionFull :: FnEnv -> Int -> MSection -> Gen ()
genSectionFull fe d sect = case sect of
  -- an affine handler's switch to its own environment, in the form the
  -- rest of the case can observe (the other form is a no-op, in 'genInstr')
  Ins (InLocal i) rest
    | on "requests", swLocalObserving (envSwitches (feEnv fe)), not (localUnobserved rest) -> genInLocal fe d i rest sect
  Ins i rest -> genInstr fe d i sect (\d' -> genSection fe d' rest)
  Yield args -> genYield fe d args sect
  -- a tail call would leave an environment switch in force (see 'localEnds')
  Call {} | localEnds fe -> exitResume fe d sect
  App {} | localEnds fe -> exitResume fe d sect
  Call _ cix comb args -> genCall fe d cix comb args sect
  App _ r args | on "app" -> genApp fe d r args sect
  Match i br -> do
    x <- loadU (d - i)
    genBranch fe d x br sect
  DMatch mr i br -> genDMatch fe d i mr br sect
  NMatch _ i br -> do
    x <- loadU (d - i)
    genBranch fe d x br sect
  Let binding bcix f body cell -> genLet fe d binding bcix f body cell sect
  RMatch i pu br | on "requests" -> genRMatch fe d i pu br sect
  -- the interpreter takes these: a request match with requests disabled,
  -- the slow call path with it disabled, a jump to a continuation, and the
  -- two ways a function stops
  RMatch {} -> exitResume fe d sect
  App {} -> exitResume fe d sect
  Jump {} -> exitResume fe d sect
  Die {} -> exitResume fe d sect
  Exit -> exitResume fe d sect
  where
    on = enabled fe

-- | Whether a feature is on (see Config's @disabled@).
enabled :: FnEnv -> Text -> Bool
enabled fe name = name `notElem` envDisabled (feEnv fe)

-- | A @Let@. A binding that is a call to a known function becomes a native
-- call. Other bindings are generated inline: their exits write a frame
-- record for this @Let@, and their @Yield@ delivers the results to the
-- body. If neither works, the interpreter takes the @Let@, and pushes the
-- frame itself.
genLet :: FnEnv -> Int -> MSection -> CombIx -> Int -> MSection -> Ptr NativeCell -> MSection -> Gen ()
genLet fe d binding bcix@(CIx _ _ w) f body cell sect = case EC.lookup w (envCombs env) of
  Just (Comb (LamI bodyArity _ _ _) _)
    | m <- bodyArity - d,
      m >= 0 -> case binding of
        -- a constant or a closure built in place is one slot: on top of a
        -- wide result, with copies below it ('padResults')
        Call _ ccix comb ZArgs
          | m == resultWidth,
            Just (Pair u ix) <- cachedConstant fe ccix comb -> do
              pushCached (d + m - 1) u ix
              padBelow (d + m) m
              genSection fe (d + m) body
        App _ (MCode.Env ccix comb) ZArgs
          | m == resultWidth,
            Just (Pair u ix) <- cachedConstant fe ccix comb -> do
              pushCached (d + m - 1) u ix
              padBelow (d + m) m
              genSection fe (d + m) body
        Call _ _ comb args
          | Comb (LamI arity _ csect ccell) _ <- unRComb comb,
            let srcs = argSources fe d args,
            D.size srcs == arity -> do
              bcell <- bodyCell
              ix <- addFrame env (Frame bcix f body bcell)
              genNonTailCall fe d d ccell srcs m sect (Just (Pair ix d)) $ do
                unless (mayYieldWitness csect) (markPlain (d + m))
                genSection fe (d + m) body
        App _ r@(MCode.Env ccix comb) args
          | enabled fe "app",
            Comb (LamI arity _ _ ccell) _ <- unRComb comb,
            let srcs = argSources fe d args,
            D.size srcs == arity -> do
              bcell <- bodyCell
              ix <- addFrame env (Frame bcix f body bcell)
              genNonTailCall fe d d ccell srcs m sect (Just (Pair ix d)) $
                genSection fe (d + m) body
          -- Fewer arguments than the function takes: the value of the binding
          -- is a partial application, built in place from the function's
          -- closure in the pool ('genNameInline').
          | enabled fe "name",
            Nothing <- feFast fe,
            m == resultWidth,
            Comb info@(LamI arity _ _ _) _ <- unRComb comb,
            let srcs = argSources fe d args,
            not (D.null srcs),
            D.size srcs < arity,
            Just pix <- Map.lookup (KeyComb ccix info) (envPool env) -> do
              genNameInline fe (d + m - 1) pix srcs
              padBelow (d + m) m
              genSection fe (d + m) body
          | enabled fe "app",
            ZArgs <- args,
            m == resultWidth,
            Just ix <- combConstant fe r -> do
              poolConstant fe (d + m - 1) ix
              padBelow (d + m) m
              genSection fe (d + m) body
          | otherwise -> exitResume fe d sect
        App _ (Stk i) args | enabled fe "app" -> do
          bcell <- bodyCell
          ix <- addFrame env (Frame bcix f body bcell)
          genClosureCall fe d d (d - i) (argSources fe d args) m sect (Just (Pair ix d)) $
            genSection fe (d + m) body
        _ | startsSupported (envSwitches env) binding -> do
          bcell <- bodyCell
          ix <- addFrame env (Frame bcix f body bcell)
          bodyL <- freshLabel "body"
          let fe' = fe {feEnclosing = Enclosing ix d bodyL m (liveAt env (currentBase fe) (d + m) body) <| feEnclosing fe}
          ok <- attempt (withKinds (genSection fe' d binding))
          if ok
            then do
              startBlock bodyL
              genSection fe (d + m) body
            else exitResume fe d sect
        _ -> exitResume fe d sect
  _ -> exitResume fe d sect
  where
    env = feEnv fe
    -- A Let inside a binding carries no cell (see attachNativeCells): its
    -- body combinator's arity counts the enclosing function's slots, so
    -- the interpreter can't enter it. An auxiliary function generated
    -- here, with the current frame base, can be.
    bodyCell
      | cell /= noNativeCell = pure cell
      | otherwise = case EC.lookup w (envCombs env) of
          Just (Comb (LamI bodyArity _ _ _) _) ->
            maybe noNativeCell (\(Pair _ c) -> c) <$> genAuxFunction True fe bodyArity (currentBase fe) body
          _ -> pure noNativeCell

-- | Loads @m@ results left on the stack above offset @base@ into their slots.
loadResults :: Int -> Int -> Gen ()
loadResults base m =
  forM_ [1 .. m] $ \j -> do
    ua <- stackAddrU (base + j)
    u <- fresh "u"
    emit (u <> " = load i64, ptr " <> ua)
    storeU (base + j) u
    ba <- stackAddrB (base + j)
    b <- fresh "b"
    emit (b <> " = load ptr, ptr " <> ba)
    storeB (base + j) b

-- | A native call that returns here. The callee's frame starts at offset
-- @base@ (the current depth for a @Let@ binding, or an enclosing binding's
-- base for a tail call inside one); its arguments come from the slots
-- @srcs@ at the current depth @d@. On @OK@ the continuation runs with the
-- results on the stack above @base@. Otherwise the slots up to @base@ are
-- written back, the frame record for this @Let@ (if given: index and frame
-- size) and those of the enclosing bindings are written, and the status is
-- passed on. If the callee can't be called, the interpreter resumes at
-- @sect@.
-- | The slots to write back when a call made at @base@ unwinds: what the
-- body that gets the callee's @m@ results reads, and the enclosing
-- bindings' bodies after it (see 'liveAt').
bodyLive :: FnEnv -> Int -> Int -> MSection -> Maybe IS.IntSet
bodyLive fe base m body = liveAt (feEnv fe) (currentBase fe) (base + m) body <+> enclosingLive fe

genNonTailCall :: FnEnv -> Int -> Int -> Ptr NativeCell -> Deque Int -> Int -> MSection -> Maybe (Pair Int Int) -> Gen () -> Gen ()
genNonTailCall fe d base ccell srcs m sect ownFrame continue
  -- a worker of this module: the callee's result pairs are the slots the
  -- let binds (a product-return worker's leaves), or it fills the result
  -- width
  | Just wk <- Map.lookup ccell (envWorkers (feEnv fe)),
    wArity wk == D.size srcs,
    maybe (m == resultWidth) (== m) (wStatic wk) =
      genWorkerCallTo fe d base ("@" <> wName wk) (workerWidth wk) m srcs sect ownFrame continue
  | m == resultWidth,
    Map.notMember ccell (envLocal (feEnv fe)),
    workerArityOk (D.size srcs),
    enabled fe "xcall" =
      genCellCall fe d base ccell srcs m sect ownFrame continue
  | otherwise =
      genNonTailCallWith fe d base (loadCallee (feEnv fe) ccell) (fpPlus (base + D.size srcs)) srcs m sect ownFrame continue

-- | A call to a function outside this module, through its cell: by the
-- register entry when the cell has one, with the arguments and the result
-- in registers as for a worker of this module ('genWorkerCallTo'), and
-- otherwise through the uniform entry and the stack
-- ('genNonTailCallWith'). Both paths leave the results in their slots and
-- meet before the continuation. Off under @UNISON_JIT_DISABLE=xcall@.
genCellCall :: FnEnv -> Int -> Int -> Ptr NativeCell -> Deque Int -> Int -> MSection -> Maybe (Pair Int Int) -> Gen () -> Gen ()
genCellCall fe d base ccell srcs m sect ownFrame continue = do
  let env = feEnv fe
      n = D.size srcs
  Pair fx noEntry <- loadRegisterEntry env ccell
  regL <- freshLabel "xreg"
  uniL <- freshLabel "xuniform"
  joinL <- freshLabel "xjoin"
  emit ("br i1 " <> noEntry <> ", label %" <> uniL <> ", label %" <> regL <> unlikely)
  startBlock regL
  genWorkerCallTo fe d base fx resultWidth m srcs sect ownFrame (emit ("br label %" <> joinL))
  startBlock uniL
  genNonTailCallWith fe d base (loadCallee env ccell) (fpPlus (base + n)) srcs m sect ownFrame (emit ("br label %" <> joinL))
  startBlock joinL
  continue

-- | 'genNonTailCall' with the callee given by a generator (the code
-- pointer and an i1 saying the call can't be made), and the callee's
-- stack pointer given by another, run after the arguments are in place
-- (a closure call copies its captured arguments there). The callee's @m@
-- results are loaded from the stack into their slots before the
-- continuation runs.
genNonTailCallWith :: FnEnv -> Int -> Int -> Gen (Pair Text Text) -> Gen Text -> Deque Int -> Int -> MSection -> Maybe (Pair Int Int) -> Gen () -> Gen ()
genNonTailCallWith fe d base getCallee getTop srcs m sect ownFrame continue = do
  let n = D.size srcs
  Pair fnp skip <- getCallee
  slow <- exitBlock fe d (Resume (feCix fe) sect)
  guardL <- freshLabel "guard"
  emit ("br i1 " <> skip <> ", label %" <> slow <> ", label %" <> guardL <> unlikely)
  startBlock guardL
  cStackGuard fe slow
  -- arguments go above the callee's base, as moveArgs would put them
  vals <- loadSources srcs
  iforM_ vals $ \j (Pair u b) -> do
    ua <- stackAddrU (base + n - j)
    emit ("store i64 " <> u <> ", ptr " <> ua)
    ba <- stackAddrB (base + n - j)
    pushOld fe [ba]
    emit ("store ptr " <> b <> ", ptr " <> ba)
  bp <- fpPlus base
  top <- getTop
  r <- fresh "r"
  emit (r <> " = call i64 " <> fnp <> "(ptr %ctx, i64 " <> bp <> ", i64 " <> bp <> ", i64 " <> top <> ")")
  ok <- fresh "ok"
  emit (ok <> " = icmp eq i64 " <> r <> ", 0")
  -- the callee is exiting: record the frames the interpreter would have
  -- pushed, and pass the status along
  unwind <- sideBlock "unwind" (unwindWith fe base (bodyLive fe base m sect) ownFrame r)
  contL <- freshLabel "cont"
  emit ("br i1 " <> ok <> ", label %" <> contL <> ", label %" <> unwind <> likely)
  startBlock contL
  loadResults base m
  continue

-- | The C stack guard: branches to @slow@ instead of going on to a call
-- when the budget for native non-tail calls is used up. A worker has
-- checked at entry (see 'genHead') and doesn't check again here. Every
-- cycle of calls still passes a check: an edge without one goes from a
-- worker to a function with the uniform signature, whose own calls check.
cStackGuard :: FnEnv -> Text -> Gen ()
cStackGuard fe _ | feWorker fe = pure ()
cStackGuard fe slow = do
  let env = feEnv fe
  csp <- fresh "csp"
  emit (csp <> " = call ptr @llvm.stacksave.p0()")
  cspi <- fresh "csp"
  emit (cspi <> " = ptrtoint ptr " <> csp <> " to i64")
  lim <- ctxField env oCStackLimit
  limv <- fresh "lim"
  emit (limv <> " = load i64, ptr " <> lim)
  deep <- fresh "deep"
  emit (deep <> " = icmp ult i64 " <> cspi <> ", " <> limv)
  callL <- freshLabel "call"
  emit ("br i1 " <> deep <> ", label %" <> slow <> ", label %" <> callL <> unlikely)
  startBlock callL

-- | What a caller does when its callee comes back with the status in
-- register @r@, which isn't OK: write the slots up to @base@ back to the
-- stack, write the frame record for this @Let@ (if given) and those of
-- the enclosing bindings, and return the status.
unwindWith :: FnEnv -> Int -> Maybe IS.IntSet -> Maybe (Pair Int Int) -> Text -> Gen ()
unwindWith fe base live ownFrame r = joinShared fe base live False ownFrame r

-- | A call to a function of this module that has a worker, expecting one
-- result: the arguments go in registers and the result comes back in
-- registers, so the Unison stack isn't touched unless the callee exits.
-- The callee's frame still has its place on the stack, above @base@, and
-- this function's stack check has made room for its arguments there
-- (the callee writes them if it exits before anything else).
--
-- The worker may come back asking for a tail call it couldn't make
-- itself ('statusTailCall'): its callee's arguments are on the stack
-- above @base@, and the call is made here, as a plain call through the
-- stack.
--
-- @callee@ is the worker's name, or a register holding a register entry of
-- another module ('genCellCall'), @width@ the result pairs it returns and
-- @m@ the slots the caller takes: the result width, which a narrow
-- callee's one pair fills, or a product-return worker's width.
genWorkerCallTo :: FnEnv -> Int -> Int -> Text -> Int -> Int -> Deque Int -> MSection -> Maybe (Pair Int Int) -> Gen () -> Gen ()
genWorkerCallTo fe d base callee width m srcs sect ownFrame continue = do
  let env = feEnv fe
      n = D.size srcs
  slow <- exitBlock fe d (Resume (feCix fe) sect)
  -- the callee stress mode still takes the slow path now and then
  when (envStressCallee env) $ do
    fire <- stressFire env oStressCalleeLeft oStressCallee
    goL <- freshLabel "go"
    emit ("br i1 " <> fire <> ", label %" <> slow <> ", label %" <> goL <> unlikely)
    startBlock goL
  cStackGuard fe slow
  vals <- loadSources srcs
  useK (base + max n m)
  bp <- fpPlus base
  r <- fresh "r"
  args <- passArgs env (D.reverse vals)
  emit (r <> " = call " <> workerCC <> " " <> workerRet width <> " " <> callee <> "(ptr %ctx, i64 " <> bp <> args <> ")")
  -- a narrow callee's one pair fills every result slot
  (st, results) <- fmap (if m == resultWidth then padResults else id) <$> unpackWorkerRet width r
  let (ru, rb) = case results of
        Pair u b :<| _ -> (u, b)
        Empty -> ("undef", "undef")
      w = m
  ok <- fresh "ok"
  emit (ok <> " = icmp eq i64 " <> st <> ", 0")
  callL <- curLabel
  contL <- freshLabel "cont"
  notOkL <- freshLabel "notok"
  tailL <- freshLabel "tailcall"
  tailOkL <- freshLabel "tailcall.ok"
  unwindL <- freshLabel "unwind"
  emit ("br i1 " <> ok <> ", label %" <> contL <> ", label %" <> notOkL <> likely)
  -- not OK: a tail call to make, or an exit
  r2 <- fresh "r"
  sideBlockNamed notOkL $ do
    tc <- fresh "tc"
    emit (tc <> " = icmp eq i64 " <> st <> ", " <> tshow statusTailCall)
    emit ("br i1 " <> tc <> ", label %" <> tailL <> ", label %" <> unwindL <> unlikely)
  u2 <- fresh "u"
  b2 <- fresh "b"
  sideBlockNamed tailL $ do
    fn <- fresh "fn"
    emit (fn <> " = inttoptr i64 " <> ru <> " to ptr")
    top <- fresh "top"
    emit (top <> " = ptrtoint ptr " <> rb <> " to i64")
    emit (r2 <> " = call i64 " <> fn <> "(ptr %ctx, i64 " <> bp <> ", i64 " <> bp <> ", i64 " <> top <> ")")
    ok2 <- fresh "ok"
    emit (ok2 <> " = icmp eq i64 " <> r2 <> ", 0")
    emit ("br i1 " <> ok2 <> ", label %" <> tailOkL <> ", label %" <> unwindL <> likely)
  -- the tail call made for the worker returned through the stack: the
  -- result slots are above the base
  tailVals <- forM [0 .. w - 1] $ \_ -> Pair <$> fresh "u" <*> fresh "b"
  sideBlockNamed tailOkL $ do
    iforM_ (D.fromList tailVals) $ \j (Pair tu tb) -> do
      ua <- stackAddrU (base + w - j)
      emit (tu <> " = load i64, ptr " <> ua)
      ba <- stackAddrB (base + w - j)
      emit (tb <> " = load ptr, ptr " <> ba)
    emit ("br label %" <> contL)
  sideBlockNamed unwindL $ do
    status <- fresh "status"
    emit (status <> " = phi i64 [ " <> st <> ", %" <> notOkL <> " ], [ " <> r2 <> ", %" <> tailL <> " ]")
    unwindWith fe base (bodyLive fe base w sect) ownFrame status
  startBlock contL
  -- the phis first, all of them: a block's phis must be grouped at its top
  joined <- forM (zip (D.toList results) tailVals) $ \(Pair ru' rb', Pair tu tb) -> do
    u <- fresh "u"
    emit (u <> " = phi i64 [ " <> ru' <> ", %" <> callL <> " ], [ " <> tu <> ", %" <> tailOkL <> " ]")
    b <- fresh "b"
    emit (b <> " = phi ptr [ " <> rb' <> ", %" <> callL <> " ], [ " <> tb <> ", %" <> tailOkL <> " ]")
    pure (Pair u b)
  iforM_ (D.fromList joined) $ \j (Pair u b) -> do
    storeU (base + w - j) u
    storeB (base + w - j) b
  let _ = (u2, b2)
  continue

-- | Runs a generator that may fail. On failure the state is rolled back
-- (except the name counter) and False is returned; nothing was emitted.
attempt :: Gen () -> Gen Bool
attempt g = do
  before <- get
  g
  after <- get
  case gsFailed after of
    Nothing -> pure True
    Just why -> do
      put before {gsFresh = gsFresh after, gsNotes = gsNotes after |> why, gsNotWorker = gsNotWorker after}
      pure False

-- | Branch on an i64 value. @arm@ generates one arm at depth @d@; if it
-- can't (a data match arm that needs fields the native path doesn't
-- push), that arm exits at the whole section instead.
genBranch :: FnEnv -> Int -> Text -> GBranch (RComb Val) -> MSection -> Gen ()
genBranch fe d x br sect = genBranchWith fe d x br sect (\_ (Arm _ s) -> genSection fe d s)

-- | 'genBranch' with the code for an arm supplied: it gets the case's
-- constructor tag (or word) and the arm, with the field count it binds.
genBranchWith :: FnEnv -> Int -> Text -> GBranch (RComb Val) -> MSection -> (Word64 -> Arm (RComb Val) -> Gen ()) -> Gen ()
genBranchWith fe d x br sect armCode = case br of
  Test1 u y n -> do
    c <- fresh "is"
    emit (c <> " = icmp eq i64 " <> x <> ", " <> signed u)
    ly <- block "yes" (armCode u y)
    ln <- block "no" (genSection fe d n)
    emit ("br i1 " <> c <> ", label %" <> ly <> ", label %" <> ln)
  Test2 u cu v cv e -> do
    lu <- block "case" (armCode u cu)
    lv <- block "case" (armCode v cv)
    le <- block "default" (genSection fe d e)
    emit ("switch i64 " <> x <> ", label %" <> le <> " [ i64 " <> signed u <> ", label %" <> lu <> "  i64 " <> signed v <> ", label %" <> lv <> " ]")
  TestW df cs -> do
    ldf <- block "default" (genSection fe d df)
    arms <- foldM (\acc (w, a) -> (\l -> acc |> ("i64 " <> signed w <> ", label %" <> l)) <$> block "case" (armCode w a)) D.empty (EC.mapToList cs)
    emit ("switch i64 " <> x <> ", label %" <> ldf <> " [ " <> intercalateT " " arms <> " ]")
  -- matches on text and on big numbers are the interpreter's
  TestT {} -> exitResume fe d sect
  TestY {} -> exitResume fe d sect
  where
    -- an arm off to the side (the default arm has no constructor and runs
    -- at depth d); one that can't be generated exits at the match
    block base code = do
      label <- freshLabel base
      ok <- attempt (withKinds (sideBlockNamed label code))
      unless ok $ sideBlockNamed label (exitResume fe d sect)
      pure label

signed :: Word64 -> Text
signed w = tshow (fromIntegral w :: Int64)

-- | Branch on the constructor of a data value: a boolean still in a
-- register is one branch, anything else a dispatch on the closure.
genDMatch :: FnEnv -> Int -> Int -> Maybe Reference -> GBranch (RComb Val) -> MSection -> Gen ()
genDMatch fe d i mr br sect =
  slotKind (d - i) >>= \case
    Just c -> genBoolBranch fe d c br sect
    Nothing -> genDMatchClosure fe d i mr br sect

-- | A match on a boolean that is still an i1: one branch. False is
-- constructor 0, true is 1.
genBoolBranch :: FnEnv -> Int -> Text -> GBranch (RComb Val) -> MSection -> Gen ()
genBoolBranch fe d c br sect = case br of
  Test1 u (Arm _ y) n -> two (if u == 1 then Pair y n else Pair n y)
  Test2 u (Arm _ cu) v (Arm _ cv) e -> two (Pair (pick 1 u cu v cv e) (pick 0 u cu v cv e))
  TestW df cs -> two (Pair (maybe df armSection (EC.lookup 1 cs)) (maybe df armSection (EC.lookup 0 cs)))
  TestT {} -> exitResume fe d sect
  TestY {} -> exitResume fe d sect
  where
    pick t u cu v cv e
      | u == t = cu
      | v == t = cv
      | otherwise = e
    two (Pair t f) = do
      lt <- arm "true" t
      lf <- arm "false" f
      emit ("br i1 " <> c <> ", label %" <> lt <> ", label %" <> lf)
    arm base s = do
      label <- freshLabel base
      ok <- attempt (withKinds (sideBlockNamed label (genSection fe d s)))
      unless ok $ sideBlockNamed label (exitResume fe d sect)
      pure label

-- | A match on a data closure. Each arm's field count ('Arm', from the
-- ANF case the arm was emitted for) fixes the shape of the
-- object the arm is for: no fields is @GEnum@, 1 to 6 are @GData1@ to
-- @GData6@, more is @GDataG@. The shape is what the pointer tag gives,
-- from bits already in a register (tag 7, which @GData3@, @GData4@,
-- @GData6@ and @GDataG@ share, with a load of the info pointer). So the
-- dispatch is over the shapes the arms have: a shape with one arm, in a
-- match with no default of its own (so one in which every constructor has
-- an arm), branches straight to it; otherwise the shape's block loads the
-- packed tag and switches on the constructor number, as the interpreter's
-- @dataBranch@ does. A data value of a shape no arm has runs the default
-- arm (at depth d, nothing pushed, as @dataBranch@ does for a constructor
-- without an arm) when the match has one, and anything else exits to the
-- interpreter, which raises its own error.
--
-- The field count native code reads is always the object's: for shapes 0
-- to 6 the pointer tag that selected the arm is the count; a wide
-- constructor's arm first checks the object's two arrays hold exactly
-- its count ('requireWide'). No declaration of the type is consulted, so
-- code whose types the runtime never saw declared (code sent over the
-- network) compiles like any other, and a value with an unusual field
-- count is read as far as it goes and never past.
--
-- What that leaves is type confusion: a match on type T applied to a
-- value of type U with the same shape, which only ill-typed code can
-- arrange (Any.unsafeExtract, a value built elsewhere) and which the
-- interpreter does not check either (its dataBranch picks the arm by
-- constructor number alone). For shapes 0 to 6 the layout is fixed by
-- the pointer tag, so such a value is at worst matched wrongly. For the
-- shared tag 7 the info pointer only says "some type's wide
-- constructor", so a lone wide arm compares the whole packed tag, type
-- number included, before reading.
genDMatchClosure :: FnEnv -> Int -> Int -> Maybe Reference -> GBranch (RComb Val) -> MSection -> Gen ()
genDMatchClosure fe d i mr br sect = do
  let env = feEnv fe
      ls = envLayouts env
  p <- loadB (d - i)
  raw <- fresh "raw"
  emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
  other <- exitBlock fe d (Resume (feCix fe) sect)
  case br of
    TestT {} -> exitResume fe d sect
    TestY {} -> exitResume fe d sect
    _ -> do
      tagBits <- fresh "ptrtag"
      emit (tagBits <> " = and i64 " <> raw <> ", 7")
      base <- fresh "base"
      emit (base <> " = sub i64 " <> raw <> ", " <> tagBits)
      let -- the constructors with an arm, with the field count each binds
          ctors = [(u, n) | (u, Arm n _) <- branchArms br]
          shapeOf n = min n 7 -- 7 is DataG
          layoutOf s = if s <= 6 then lData ls V.! s else lDataG ls
          armsOfShape s = [c | c@(_, n) <- ctors, shapeOf n == s]
          -- a default arm of the match's own, as opposed to the "missing
          -- case" the emitter puts where the source had none
          hasDefault = case branchDefaultOf br of
            Die _ -> False
            _ -> True
          -- an arm off to the side; one that can't be generated exits at the match
          armBlock name code = do
            label <- freshLabel name
            ok <- attempt (withKinds (sideBlockNamed label code))
            unless ok $ sideBlockNamed label (exitResume fe d sect)
            pure label
      defaultL <-
        if hasDefault
          then Just <$> armBlock "default" (genSection fe d (branchDefaultOf br))
          else pure Nothing
      let -- where a data value of a constructor without an arm goes
          noArm = maybe other id defaultL
          -- an arm: a block that pushes the object's fields and falls into
          -- the arm's body, which is a block of its own so that an unboxed
          -- constructor, whose fields come from slots, can enter it too
          armFor (u, n) = case branchArmOf br u of
            Nothing -> pure (noArm, Nothing)
            Just (Arm _ body) -> do
              label <- freshLabel "case"
              bodyL <- freshLabel "arm"
              ok <- attempt $ withKinds $ do
                sideBlockNamed label $ do
                  when (n >= 7) (requireWide fe base n other)
                  when (n > 0) (pushFields fe d base n other)
                  emit ("br label %" <> bodyL)
                sideBlockNamed bodyL (genSection fe (d + n) body)
              if ok
                then pure (label, Just bodyL)
                else do
                  sideBlockNamed label (exitResume fe d sect)
                  pure (label, Nothing)
      armsAll <- forM ctors $ \c -> do
        (label, mbody) <- armFor c
        pure (c, label, mbody)
      let -- the block for a shape: the arm itself when it is the only one
          -- and no constructor is without an arm; otherwise a load of the
          -- packed tag at the shape's offset and a switch on the
          -- constructor number, or for a lone wide constructor a compare
          -- of the whole tag
          shapeBlock s = case armsOfShape s of
            [] -> pure noArm
            cs -> do
              let arms = [Pair u al | ((u, n), al, _) <- armsAll, (u, n) `elem` cs]
              case arms of
                [Pair _ al] | not hasDefault, s /= 7 -> pure al
                _ -> do
                  l <- freshLabel (if s == 7 then "wide" else "shape")
                  sideBlockNamed l $ do
                    let layout = layoutOf s
                    addr <- fresh "tag.a"
                    emit (addr <> " = add i64 " <> base <> ", " <> tshow (lFieldOffset layout (lPtrs layout)))
                    ptr <- fresh "tag.p"
                    emit (ptr <> " = inttoptr i64 " <> addr <> " to ptr")
                    packed <- fresh "packed"
                    emit (packed <> " = load i64, ptr " <> ptr)
                    case arms of
                      [Pair u al]
                        | s == 7,
                          Just rt <- mr >>= \r -> Map.lookup r (envTypeNumbers env) -> do
                            let PackedTag want = TT.packTags (TT.RTag rt) (TT.CTag (fromIntegral u))
                            ok <- fresh "sametag"
                            emit (ok <> " = icmp eq i64 " <> packed <> ", " <> tshow want)
                            emit ("br i1 " <> ok <> ", label %" <> al <> ", label %" <> noArm)
                      _ -> do
                        tag <- fresh "tag"
                        emit (tag <> " = and i64 " <> packed <> ", 65535") -- maskTags
                        emit ("switch i64 " <> tag <> ", label %" <> noArm <> " [ " <> intercalateT " " (D.fromList (map (\(Pair u al) -> "i64 " <> tshow u <> ", label %" <> al) arms)) <> " ]")
                  pure l
      -- every data shape gets a block: a shape with no arm goes to the
      -- default arm (or exits, without one)
      entries <- forM [0 .. 7] $ \s -> Pair (layoutOf s) <$> shapeBlock s
      -- an unboxed constructor (Unison.Runtime.Wide): the slot's closure is
      -- a witness, which shares the type-tag closures' info pointer, and
      -- says how many fields follow in the slots below; the constructor
      -- number is in the slot's word. The fields are copied up to where
      -- the arm expects them pushed, and the arm's body is entered.
      -- A witness can only be in a slot with its field slots in the frame
      -- below it: a match on a value lower than that (a function's argument
      -- at the frame's bottom, always boxed) gets no witness arm.
      witnessL <-
        if not wideOn || d - i - wideK < 1
          then pure other
          else do
            l <- freshLabel "witness"
            sideBlockNamed l $ do
              tagw <- loadU (d - i)
              ctor <- fresh "ctor"
              emit (ctor <> " = and i64 " <> tagw <> ", 65535")
              chain <- forM [0 .. wideWidth - 1] $ \k -> do
                wk <- freshLabel ("witness" <> tshow k)
                withKinds $ sideBlockNamed wk $ do
                  copies <- forM [((u, n), bl) | ((u, n), _, Just bl) <- armsAll, n == k] $ \((u, n), bl) -> do
                    cp <- freshLabel "fields"
                    sideBlockNamed cp $ do
                      forM_ [0 .. n - 1] $ \j -> do
                        fu <- loadU (d - i - 1 - j)
                        fb <- loadB (d - i - 1 - j)
                        storeU (d + n - j) fu
                        storeB (d + n - j) fb
                      emit ("br label %" <> bl)
                    pure (Pair u cp)
                  emit ("switch i64 " <> ctor <> ", label %" <> noArm <> " [ " <> intercalateT " " (D.fromList (map (\(Pair u cp) -> "i64 " <> tshow u <> ", label %" <> cp) copies)) <> " ]")
                pure wk
              -- which witness: the pointer against the pool's, in order
              forM_ (zip [0 ..] chain) $ \(k, wk) -> do
                wp <- witnessClosure k
                is <- fresh "is.w"
                emit (is <> " = icmp eq ptr " <> p <> ", " <> wp)
                nextL <- freshLabel "not.w"
                emit ("br i1 " <> is <> ", label %" <> wk <> ", label %" <> nextL)
                startBlock nextL
              emit ("br label %" <> other)
            pure l
      let owns = [Pair (lPtrTag layout) l | Pair layout l <- entries, lPtrTag layout /= 7, l /= other]
          shared = [Pair (lInfo layout) l | Pair layout l <- entries, lPtrTag layout == 7, l /= other] ++ [Pair (lTypeTagInfo ls) witnessL | witnessL /= other]
      sevenL <-
        if null shared
          then pure other
          else do
            l <- freshLabel "shape7"
            sideBlockNamed l $ do
              bp <- fresh "base.p"
              emit (bp <> " = inttoptr i64 " <> base <> " to ptr")
              info <- fresh "info"
              emit (info <> " = load i64, ptr " <> bp)
              emit ("switch i64 " <> info <> ", label %" <> other <> " [ " <> intercalateT " " (D.fromList (map (\(Pair inf al) -> "i64 " <> tshow inf <> ", label %" <> al) shared)) <> " ]")
            pure l
      emit ("switch i64 " <> tagBits <> ", label %" <> other <> " [ " <> intercalateT " " (D.fromList (map (\(Pair t l) -> "i64 " <> tshow t <> ", label %" <> l) owns ++ ["i64 7, label %" <> sevenL | sevenL /= other])) <> " ]")

-- | Branches to @bad@ unless the wide constructor (@GDataG@) at untagged
-- address @base@ holds exactly @n@ fields: its boxed array has @n@
-- elements and its unboxed array @8n@ bytes. The two arrays are built from
-- one field list everywhere ('Unison.Runtime.Stack.segFromList', the
-- value decoder, 'genPack'), so a well-formed object passes; the check is
-- what lets an arm read @n@ fields of an object it knows nothing else
-- about. The interpreter's @dumpSeg@ reads the same two lengths.
requireWide :: FnEnv -> Text -> Int -> Text -> Gen ()
requireWide fe base n bad = do
  let ls = envLayouts (feEnv fe)
      rts = envRts (feEnv fe)
      layout = lDataG ls
      loadFrom from what off = do
        a <- fresh (what <> ".a")
        emit (a <> " = add i64 " <> from <> ", " <> tshow off)
        pp <- fresh (what <> ".p")
        emit (pp <> " = inttoptr i64 " <> a <> " to ptr")
        v <- fresh what
        emit (v <> " = load i64, ptr " <> pp)
        pure v
  useg <- loadFrom base "useg" (lFieldOffset layout 0)
  bseg <- loadFrom base "bseg" (lFieldOffset layout 1)
  bytes <- loadFrom useg "ubytes" (8 * rBytesCount rts)
  ptrs <- loadFrom bseg "bptrs" (8 * rPtrsCount rts)
  okU <- fresh "wide.u"
  emit (okU <> " = icmp eq i64 " <> bytes <> ", " <> tshow (8 * n))
  okB <- fresh "wide.b"
  emit (okB <> " = icmp eq i64 " <> ptrs <> ", " <> tshow n)
  ok <- fresh "wide"
  emit (ok <> " = and i1 " <> okU <> ", " <> okB)
  narrow <- fresh "narrow"
  emit (narrow <> " = xor i1 " <> ok <> ", true")
  branchIf "wide" narrow bad

-- | The arms of a branch with their constructor numbers (none for a text
-- or bytes match).
branchArms :: GBranch c -> [(Word64, Arm c)]
branchArms = \case
  Test1 v cv _ -> [(v, cv)]
  Test2 v cv w cw _ -> [(v, cv), (w, cw)]
  TestW _ cs -> EC.mapToList cs
  _ -> []

-- | The arm of a branch for a constructor number, if it has one.
branchArmOf :: GBranch c -> Word64 -> Maybe (Arm c)
branchArmOf br u = case br of
  Test1 v cv _ -> if u == v then Just cv else Nothing
  Test2 v cv w cw _ -> if u == v then Just cv else if u == w then Just cw else Nothing
  TestW _ cs -> EC.lookup u cs
  _ -> Nothing

-- | The default arm of a branch.
branchDefaultOf :: GBranch c -> GSection c
branchDefaultOf = \case
  Test1 _ _ df -> df
  Test2 _ _ _ _ df -> df
  TestW df _ -> df
  TestT df _ -> df
  TestY df _ -> df

-- | Loads the packed tag of the data closure whose tagged pointer is the
-- i64 in @raw@, admitting the given shapes: a switch on the pointer tag
-- for the shapes that have their own, then, for pointer tag 7, a switch
-- on the info pointer for the shapes that share it. Anything else
-- branches to @other@. Gives the untagged address and the tag word.
-- | Loads the packed tag of the data closure whose tagged address is
-- @raw@, whatever its shape among @kinds@ (anything else branches to
-- @other@). Gives the untagged address, the packed tag and the shape found,
-- as an index into @kinds@.
loadPackedTag :: Text -> Text -> [Layout] -> Gen (Triple Text Text Text)
loadPackedTag raw other kinds = do
  tagBits <- fresh "ptrtag"
  emit (tagBits <> " = and i64 " <> raw <> ", 7")
  base <- fresh "base"
  emit (base <> " = sub i64 " <> raw <> ", " <> tagBits)
  dispatch <- freshLabel "dispatch"
  let own = filter ((/= 7) . lPtrTag) kinds
      shared = filter ((== 7) . lPtrTag) kinds
      -- one block per shape, loading the packed tag from its offset
      loadIn layout = do
        l <- freshLabel "kind"
        packed <- fresh "packed"
        sideBlockNamed l $ do
          addr <- fresh "tag.a"
          emit (addr <> " = add i64 " <> base <> ", " <> tshow (lFieldOffset layout (lPtrs layout)))
          ptr <- fresh "tag.p"
          emit (ptr <> " = inttoptr i64 " <> addr <> " to ptr")
          emit (packed <> " = load i64, ptr " <> ptr)
          emit ("br label %" <> dispatch)
        pure (Triple layout l packed)
  owns <- mapM loadIn own
  shareds <- mapM loadIn shared
  sevenL <-
    if null shareds
      then pure other
      else do
        l <- freshLabel "kind7"
        sideBlockNamed l $ do
          bp <- fresh "base.p"
          emit (bp <> " = inttoptr i64 " <> base <> " to ptr")
          info <- fresh "info"
          emit (info <> " = load i64, ptr " <> bp)
          emit ("switch i64 " <> info <> ", label %" <> other <> " [ " <> intercalateT " " (D.fromList (map (\(Triple layout l' _) -> " i64 " <> tshow (lInfo layout) <> ", label %" <> l') shareds)) <> " ]")
        pure l
  emit ("switch i64 " <> tagBits <> ", label %" <> other <> " [ " <> intercalateT " " (D.fromList (map (\(Triple layout l _) -> " i64 " <> tshow (lPtrTag layout) <> ", label %" <> l) owns ++ [" i64 7, label %" <> sevenL | not (null shareds)])) <> " ]")
  startBlock dispatch
  packed <- fresh "packed"
  emit (packed <> " = phi i64 " <> intercalateT ", " (D.fromList (map (\(Triple _ l v) -> "[ " <> v <> ", %" <> l <> " ]") (owns ++ shareds))))
  shape <- fresh "shape"
  let indexOf layout = maybe 0 id (lookup (lInfo layout) (zip (map lInfo kinds) [0 :: Int ..]))
  emit (shape <> " = phi i64 " <> intercalateT ", " (D.fromList (map (\(Triple layout l _) -> "[ " <> tshow (indexOf layout) <> ", %" <> l <> " ]") (owns ++ shareds))))
  pure (Triple base packed shape)

-- | A match on a request closure (an affine handler's @RMatch@). The
-- closure is a data constructor like any other; its packed tag is
-- @ability << 16 | constructor@, and zero for the pure request, @Data1
-- effectRef 0 v@, whose one field is the handled computation's value. The
-- branches are keyed by ability number, then constructor, and an arm
-- pushes its constructor's fields as a data match does, its count from
-- the arm itself ('Arm') once the object is seen to have
-- that shape: the pointer tag's (and for tag 7 the info pointer's) shape
-- must be the count's, and a wide constructor's arrays must hold exactly
-- the count ('requireWide'). An ability or constructor without an arm, or
-- a closure of another kind or shape, is the interpreter's (it dies with
-- "unhandled ability").
genRMatch :: FnEnv -> Int -> Int -> MSection -> EC.EnumMap Word64 (GBranch (RComb Val)) -> MSection -> Gen ()
genRMatch fe d i pu br sect = do
  let env = feEnv fe
      ls = envLayouts env
      kinds = V.toList (lData ls) ++ [lDataG ls]
  p <- loadB (d - i)
  raw <- fresh "raw"
  emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
  other <- exitBlock fe d (Resume (feCix fe) sect)
  Triple base packed shape <- loadPackedTag raw other kinds
  let PackedTag pureTag = TT.pureEffectTag
      -- the object must have the shape of an arm's count before the arm
      -- reads that many fields
      requireShape n = do
        wrong <- fresh "shape.ne"
        emit (wrong <> " = icmp ne i64 " <> shape <> ", " <> tshow (min n 7 :: Int))
        branchIf "shape" wrong other
        when (n >= 7) (requireWide fe base n other)
  isPure <- fresh "pure"
  emit (isPure <> " = icmp eq i64 " <> packed <> ", " <> tshow pureTag)
  pureL <- freshLabel "pure"
  reqL <- freshLabel "request"
  emit ("br i1 " <> isPure <> ", label %" <> pureL <> ", label %" <> reqL)
  okPure <- attempt (withKinds (sideBlockNamed pureL (requireShape 1 >> pushFields fe d base 1 other >> genSection fe (d + 1) pu)))
  unless okPure $ sideBlockNamed pureL (exitResume fe d sect)
  startBlock reqL
  ability <- fresh "ability"
  emit (ability <> " = lshr i64 " <> packed <> ", 16")
  ctor <- fresh "ctor"
  emit (ctor <> " = and i64 " <> packed <> ", 65535") -- maskTags
  arms <- forM (EC.mapToList br) $ \(e, gb) -> do
    l <- freshLabel "ability"
    let arm _ (Arm n body)
          | n == 0 = requireShape 0 >> genSection fe d body
          | otherwise = requireShape n >> pushFields fe d base n other >> genSection fe (d + n) body
    sideBlockNamed l (genBranchWith fe d ctor gb sect arm)
    pure (Pair e l)
  emit ("switch i64 " <> ability <> ", label %" <> other <> " [ " <> intercalateT " " (D.fromList (map (\(Pair e l) -> "i64 " <> tshow e <> ", label %" <> l) arms)) <> " ]")

-- | Pushes the @n@ fields of the constructor closure at untagged address
-- @base@ onto slots d+1..d+n, first field on top (as the interpreter's
-- @dumpSeg@ does).
pushFields :: FnEnv -> Int -> Text -> Int -> Text -> Gen ()
pushFields fe d base n _slow = do
  let ls = envLayouts (feEnv fe)
      rts = envRts (feEnv fe)
      loadFrom from what ty off = do
        a <- fresh (what <> ".a")
        emit (a <> " = add i64 " <> from <> ", " <> tshow off)
        pp <- fresh (what <> ".p")
        emit (pp <> " = inttoptr i64 " <> a <> " to ptr")
        v <- fresh what
        emit (v <> " = load " <> ty <> ", ptr " <> pp)
        pure v
      loadAt = loadFrom base
  if n <= 6
    then do
      -- field j: pointer j and non-pointer 1 + j (after the tag)
      let layout = lData ls V.! n
      forM_ [0 .. n - 1] $ \j -> do
        b <- loadAt "fb" "ptr" (lFieldOffset layout j)
        u <- loadAt "fu" "i64" (lFieldOffset layout (lPtrs layout + 1 + j))
        storeU (d + n - j) u >> storeB (d + n - j) b
    else do
      -- DataG: the two arrays, which hold the fields in reverse, so
      -- element j goes to slot d+1+j
      let layout = lDataG ls
      usegI <- loadAt "useg" "i64" (lFieldOffset layout 0)
      bsegI <- loadAt "bseg" "i64" (lFieldOffset layout 1)
      forM_ [0 .. n - 1] $ \j -> do
        u <- loadFrom usegI "fu" "i64" (8 * (rBytesHeader rts + j))
        b <- loadFrom bsegI "fb" "ptr" (8 * (rPtrsHeader rts + j))
        storeU (d + 1 + j) u >> storeB (d + 1 + j) b

-- | The slots that an argument list selects, top first, as frame offsets.
-- @VArgV@ means "everything in the frame above index i", and the frame
-- the interpreter sees is the innermost inline binding's, if any.
argSources :: FnEnv -> Int -> Args -> Deque Int
argSources fe d = \case
  ZArgs -> D.empty
  VArg1 i -> D.singleton (d - i)
  VArg2 i j -> D.fromList [d - i, d - j]
  VArgR i l -> D.fromList [d - i - k | k <- [0 .. l - 1]]
  VArgN v -> D.fromList [d - i | i <- primArrayToList v]
  VArgV i -> D.fromList [d - k | k <- [0 .. (d - base) - i - 1]]
  where
    base = currentBase fe

-- | Loads the selected values into registers (a parallel move must read everything first).
loadSources :: Deque Int -> Gen (Deque (Pair Text Text))
loadSources = traverse (\k -> Pair <$> loadU k <*> loadB k)

-- | Return: move the results into place as @moveArgs@ then @frameArgs@ would,
-- and hand them to the continuation.
genYield :: FnEnv -> Int -> Args -> MSection -> Gen ()
genYield fe d args _sect
  | e :<| _ <- feEnclosing fe = do
      -- inside an inline binding: the results go to the body
      let srcs = argSources fe d args
          n = D.size srcs
          w = enResults e
      -- one ordinary value fills a wide result's value slot, with copies
      -- in the slots below ('padResults')
      if n /= w && not (wideOn && n == 1 && w == wideWidth)
        then failWith "binding yields the wrong number of values"
        else do
          when (localEnds fe) (endLocal fe)
          vals <- padResults <$> loadSources srcs
          iforM_ vals $ \j (Pair u b) -> do
            storeU (enBase e + w - j) u
            storeB (enBase e + w - j) b
          emit ("br label %" <> enBody e)
genYield fe d args sect = do
  modify' (\s -> s {gsWhere = "Yield " <> UT.pack (show args) <> " (depth " <> tshow d <> ", base " <> tshow (feBase fe) <> ", arity " <> tshow (feArity fe) <> ")"})
  let base = feBase fe
  -- pending arguments (fp /= ap) mean over-application; leave that to the interpreter
  pending <- fresh "pending"
  emit (pending <> " = icmp ne i64 %ap, %fpb")
  slow <- exitBlock fe d (Resume (feCix fe) sect)
  fast <- freshLabel "yield"
  emit ("br i1 " <> pending <> ", label %" <> slow <> ", label %" <> fast <> unlikely)
  startBlock fast
  when (localEnds fe) (endLocal fe)
  let srcs = argSources fe d args
      n = D.size srcs
  vals <- loadSources srcs
  -- a worker hands its result slots back in registers
  if feWorker fe
    then
      if n == feWidth fe || (n == 1 && isNothing (feStatic fe))
        then retWorkerSlots fe "0" vals
        else modify' (\s -> s {gsFailed = Just "a worker yields other than one result", gsNotWorker = True})
    else genYieldStack fe base n vals

-- | The rest of a return through the stack: the results go above the
-- frame base, and the stack pointers into @Ctx@.
genYieldStack :: FnEnv -> Int -> Int -> Deque (Pair Text Text) -> Gen ()
genYieldStack fe base n vals = do
  let env = feEnv fe
      -- one ordinary value is padded to a wide result (the interpreter's
      -- padYield): it goes on top, the slots below it stay as they are
      w = if wideOn && n == 1 then wideWidth else n
  -- the result slots are above the frame base, within what the entry
  -- check ensured (the interpreter's padYield ensures them itself)
  useK (base + w)
  iforM_ vals $ \j (Pair u b) -> do
    ua <- stackAddrU (base + w - j)
    emit ("store i64 " <> u <> ", ptr " <> ua)
    ba <- stackAddrB (base + w - j)
    pushOld fe [ba]
    emit ("store ptr " <> b <> ", ptr " <> ba)
  ap <- ctxField env oAp
  emit ("store i64 %ap, ptr " <> ap)
  fp <- ctxField env oFp
  emit ("store i64 %ap, ptr " <> fp) -- frameArgs: fp = ap
  sp <- ctxField env oSp
  f <- fpPlus (base + w)
  emit ("store i64 " <> f <> ", ptr " <> sp)
  emit "ret i64 0"

-- | A tail call: to this function (a loop) or to another one through its cell.
genCall :: FnEnv -> Int -> CombIx -> RComb Val -> Args -> MSection -> Gen ()
genCall fe d cix comb args sect
  -- a top-level value, evaluated when it was loaded: a constant, returned
  | ZArgs <- args,
    Just (Pair u ix) <- cachedConstant fe cix comb = do
      pushCached d u ix
      genYield fe (d + 1) (VArg1 0) sect
  | e :<| _ <- feEnclosing fe = case unRComb comb of
      -- a tail call inside an inline binding is a call that returns to the body
      Comb (LamI arity _ _ ccell) _
        | let srcs = argSources fe d args,
          D.size srcs == arity ->
            genNonTailCall fe d (enBase e) ccell srcs (enResults e) sect Nothing $
              emit ("br label %" <> enBody e)
      _ -> exitResume fe d sect
  | cix == feCix fe,
    Just headL <- feHead fe = do
      let srcs = argSources fe d args
          n = D.size srcs
      if n /= feArity fe
        then exitResume fe d sect
        else do
          vals <- loadSources srcs
          iforM_ vals $ \j (Pair u b) -> do
            storeU (n - j) u
            storeB (n - j) b
          emit ("br label %" <> headL)
  | otherwise = case unRComb comb of
      Comb (LamI arity _ _ cell) _ -> do
        let srcs = argSources fe d args
            n = D.size srcs
            base = feBase fe
        if n /= arity
          then exitResume fe d sect
          else case Map.lookup cell (envWorkers env) of
            -- worker to worker: a real tail call with the arguments in registers
            Just wk
              | feWorker fe,
                workerWidth wk == feWidth fe,
                wStatic wk == feStatic fe,
                let wname = wName wk -> do
                  when (envStressCallee env) $ do
                    fire <- stressFire env oStressCalleeLeft oStressCallee
                    slow <- exitBlock fe d (Resume (feCix fe) sect)
                    goL <- freshLabel "tail"
                    emit ("br i1 " <> fire <> ", label %" <> slow <> ", label %" <> goL <> unlikely)
                    startBlock goL
                  vals <- loadSources srcs
                  r <- fresh "r"
                  wargs <- passArgs env (D.reverse vals)
                  emit (r <> " = " <> workerTail <> " " <> workerCC <> " " <> workerRet (feWidth fe) <> " @" <> wname <> "(ptr %ctx, i64 %fpb" <> wargs <> ")")
                  emit ("ret " <> workerRet (feWidth fe) <> " " <> r)
            _ -> do
              -- a worker of the module-independent width tail calls another
              -- module's register entry directly, when the cell has one
              vals <- loadSources srcs
              when (feWorker fe && isNothing (feStatic fe) && feWidth fe == resultWidth && Map.notMember cell (envLocal env) && enabled fe "xcall" && workerArityOk n) $ do
                Pair fx noEntry <- loadRegisterEntry env cell
                regL <- freshLabel "xreg"
                uniL <- freshLabel "xuniform"
                emit ("br i1 " <> noEntry <> ", label %" <> uniL <> ", label %" <> regL <> unlikely)
                startBlock regL
                r <- fresh "r"
                wargs <- passArgs env (D.reverse vals)
                emit (r <> " = " <> workerTail <> " " <> workerCC <> " " <> workerRet resultWidth <> " " <> fx <> "(ptr %ctx, i64 %fpb" <> wargs <> ")")
                emit ("ret " <> workerRet resultWidth <> " " <> r)
                startBlock uniL
              Pair fnp isNull <- loadCallee env cell
              slow <- exitBlock fe d (Resume (feCix fe) sect)
              go <- freshLabel "tail"
              emit ("br i1 " <> isNull <> ", label %" <> slow <> ", label %" <> go <> unlikely)
              startBlock go
              iforM_ vals $ \j (Pair u b) -> do
                ua <- stackAddrU (base + n - j)
                emit ("store i64 " <> u <> ", ptr " <> ua)
                ba <- stackAddrB (base + n - j)
                pushOld fe [ba]
                emit ("store ptr " <> b <> ", ptr " <> ba)
              f <- fpPlus (base + n)
              tailCallThroughStack fe fnp f
      _ -> exitResume fe d sect
  where
    env = feEnv fe

-- | A tail call to a function with the uniform signature, its arguments
-- already on the stack above the frame base, with the stack pointer in
-- @top@. A worker can't make it (the return types differ): it returns
-- 'statusTailCall' with the code pointer and stack pointer, and whoever
-- called it makes the call.
tailCallThroughStack :: FnEnv -> Text -> Text -> Gen ()
tailCallThroughStack fe fnp top
  | feWorker fe = do
      -- the callee's entry raises the high-water mark over its arguments
      fni <- fresh "fn"
      emit (fni <> " = ptrtoint ptr " <> fnp <> " to i64")
      tp <- fresh "top"
      emit (tp <> " = inttoptr i64 " <> top <> " to ptr")
      retWorker fe (tshow statusTailCall) fni tp
  | otherwise = do
      r <- fresh "r"
      emit (r <> " = musttail call i64 " <> fnp <> "(ptr %ctx, i64 %ap, i64 %fpb, i64 " <> top <> ")")
      emit ("ret i64 " <> r)

-- | A call to a function value (@App@). A known combinator used as a value
-- (@Env@) with the right number of arguments is a plain call. A value on
-- the stack (@Stk@) is called through its closure, see 'genClosureCall'.
-- Anything else (a dynamic-scope reference, a mismatched arity) is left
-- to the interpreter.
genApp :: FnEnv -> Int -> MRef -> Args -> MSection -> Gen ()
genApp fe d r args sect = case r of
  MCode.Env cix comb
    | CachedVal {} <- unRComb comb, ZArgs <- args -> genCall fe d cix comb args sect
    | Comb (LamI arity _ _ _) _ <- unRComb comb,
      D.size (argSources fe d args) == arity ->
        genCall fe d cix comb args sect
    -- Fewer arguments than the function takes: a partial application,
    -- built in place from the function's closure in the pool
    -- ('genNameInline') and yielded. The Let case above handles a
    -- binding that is the application alone; this one is reached when
    -- the binding starts with an instruction, as it does when a wide
    -- variable it captures is boxed first (Unison.Runtime.MCode.Wide),
    -- and when the application is a tail. Before 2026-11-06 both left
    -- native code, 10,000 times in the library suite's Remote.Ref row.
    | enabled fe "name",
      Nothing <- feFast fe,
      Comb info@(LamI arity _ _ _) _ <- unRComb comb,
      let srcs = argSources fe d args,
      not (D.null srcs),
      D.size srcs < arity,
      Just pix <- Map.lookup (KeyComb cix info) (envPool (feEnv fe)) -> do
        genNameInline fe d pix srcs
        -- With pending arguments (a thunk forced as `f x ()`, where f
        -- returns the thunk) the yield leaves it to the interpreter, from
        -- the slot the closure is in: resuming at @sect@ would read the
        -- closure as the application's first argument, one slot up.
        genYield fe (d + 1) (VArg1 0) (Yield (VArg1 0))
    -- the combinator as a value: a constant closure, returned
    | ZArgs <- args,
      Just ix <- combConstant fe r -> do
        poolConstant fe d ix
        genYield fe (d + 1) (VArg1 0) sect
  Stk i
    | e :<| _ <- feEnclosing fe ->
        genClosureCall fe d (enBase e) (d - i) srcs (enResults e) sect Nothing $
          emit ("br label %" <> enBody e)
    | otherwise -> genTailClosureCall fe d (closureCallee fe (feBase fe + n) (d - i) n) srcs sect
  -- An ability request: the handler is the closure the environment maps
  -- the ability's number to (see "Ability requests" in design.md), and
  -- it is called like any other function value, with the request as its
  -- argument and this frame as its continuation. A number the environment
  -- doesn't map to an affine handler is the interpreter's.
  Dyn key
    | enabled fe "requests",
      e :<| _ <- feEnclosing fe ->
        genNonTailCallWith fe d (enBase e) (dynCallee fe (enBase e + n) key n) (copyCaptured fe (enBase e + n)) srcs (enResults e) sect Nothing $
          emit ("br label %" <> enBody e)
    | enabled fe "requests" -> genTailClosureCall fe d (dynCallee fe (feBase fe + n) key n) srcs sect
  _ -> exitResume fe d sect
  where
    srcs = argSources fe d args
    n = D.size srcs

-- | A tail call to a function value whose callee is given by @getCallee@
-- (see 'closureCallee'): the arguments go above the frame base, the
-- captured ones above them, and the call goes through the stack.
genTailClosureCall :: FnEnv -> Int -> Gen (Pair Text Text) -> Deque Int -> MSection -> Gen ()
genTailClosureCall fe d getCallee srcs sect = do
  let base = feBase fe
      n = D.size srcs
  -- pending arguments would be applied to the result; the interpreter's job
  pending <- fresh "pending"
  emit (pending <> " = icmp ne i64 %ap, %fpb")
  Pair fnp skip0 <- getCallee
  skip <- fresh "skip"
  emit (skip <> " = or i1 " <> skip0 <> ", " <> pending)
  slow <- exitBlock fe d (Resume (feCix fe) sect)
  go <- freshLabel "tail"
  emit ("br i1 " <> skip <> ", label %" <> slow <> ", label %" <> go <> unlikely)
  startBlock go
  vals <- loadSources srcs
  iforM_ vals $ \j (Pair u b) -> do
    ua <- stackAddrU (base + n - j)
    emit ("store i64 " <> u <> ", ptr " <> ua)
    ba <- stackAddrB (base + n - j)
    pushOld fe [ba]
    emit ("store ptr " <> b <> ", ptr " <> ba)
  top <- copyCaptured fe (base + n)
  tailCallThroughStack fe fnp top

-- | The callee of an ability request: the handler the environment in the
-- context maps the ability number to, examined like a closure in a slot
-- (null when it isn't an affine handler's, which fails the closure check).
dynCallee :: FnEnv -> Int -> Word64 -> Int -> Gen (Pair Text Text)
dynCallee fe from key n = do
  ha <- ctxField (feEnv fe) oHenv
  henv <- fresh "henv"
  emit (henv <> " = load ptr, ptr " <> ha)
  h <- fresh "handler"
  emit (h <> " = call ptr @unison_jit_resolve_dyn(ptr " <> henv <> ", i64 " <> tshow key <> ")")
  closureCalleeFrom fe from h n

-- | A top-level value that was evaluated when it was loaded: its unboxed
-- word and the pool index of its boxed part.
cachedConstant :: FnEnv -> CombIx -> RComb Val -> Maybe (Pair Int Int)
cachedConstant fe cix comb = case unRComb comb of
  CachedVal _ v -> Pair (getUnboxedVal v) <$> Map.lookup (KeyCached cix (getBoxedVal v)) (envPool (feEnv fe))
  _ -> Nothing

-- | Pushes a cached top-level value.
pushCached :: Int -> Int -> Int -> Gen ()
pushCached d u ix = do
  usePool ix
  a <- fresh "pool.a"
  emit (a <> " = getelementptr ptr, ptr %pool, i64 " <> tshow ix)
  v <- fresh "const"
  emit (v <> " = load ptr, ptr " <> a)
  storeU (d + 1) (tshow u)
  storeB (d + 1) v

-- | The pool index of a known combinator's closure (an @App@ with no
-- arguments of a combinator with some arity), if it has one.
combConstant :: FnEnv -> MRef -> Maybe Int
combConstant fe = \case
  MCode.Env cix comb
    | Comb info@(LamI arity _ _ _) _ <- unRComb comb,
      arity > 0 ->
        Map.lookup (KeyComb cix info) (envPool (feEnv fe))
  _ -> Nothing

-- | A non-tail call to the closure in slot @k@ with the given argument
-- slots; the callee's frame starts at @base@. See 'genNonTailCall'.
genClosureCall :: FnEnv -> Int -> Int -> Int -> Deque Int -> Int -> MSection -> Maybe (Pair Int Int) -> Gen () -> Gen ()
genClosureCall fe d base k srcs m sect ownFrame continue =
  genNonTailCallWith fe d base (closureCallee fe (base + D.size srcs) k (D.size srcs)) (copyCaptured fe (base + D.size srcs)) srcs m sect ownFrame continue

-- | Examines the closure in slot @k@ for a call with @n@ supplied
-- arguments: it must be a @PAp@ whose arity is @n@ plus its captured
-- arguments, with compiled code, and the captured arguments must fit on
-- the stack above frame offset @from@, where 'copyCaptured' will put them.
-- Gives the code pointer and an i1 that is true when the call can't be
-- made natively. Leaves the captured count in @%cap.n@ and the segment
-- arrays in @%cap.u@ and @%cap.b@ for 'copyCaptured' (registers named per
-- call site through the suffix).
closureCallee :: FnEnv -> Int -> Int -> Int -> Gen (Pair Text Text)
closureCallee fe from k n = loadB k >>= \p -> closureCalleeFrom fe from p n

-- | 'closureCallee' for the closure pointer in register @p@.
closureCalleeFrom :: FnEnv -> Int -> Text -> Int -> Gen (Pair Text Text)
closureCalleeFrom fe from p n = do
  let env = feEnv fe
      ls = envLayouts env
      layout = lPAp ls
      rts = envRts env
      loadFrom from what ty off = do
        a <- fresh (what <> ".a")
        emit (a <> " = add i64 " <> from <> ", " <> tshow off)
        pp <- fresh (what <> ".p")
        emit (pp <> " = inttoptr i64 " <> a <> " to ptr")
        v <- fresh what
        emit (v <> " = load " <> ty <> ", ptr " <> pp)
        pure v
  raw <- fresh "raw"
  emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
  tagBits <- fresh "ptrtag"
  emit (tagBits <> " = and i64 " <> raw <> ", 7")
  notTag <- fresh "notpap"
  emit (notTag <> " = icmp ne i64 " <> tagBits <> ", " <> tshow (lPtrTag layout))
  base <- fresh "pap"
  emit (base <> " = and i64 " <> raw <> ", -8")
  -- The loads below are only valid for a PAp, but any closure has at
  -- least the header, and the payload words read are within the
  -- allocation of a PAp; for another kind they may read past its
  -- payload, so they are guarded by a branch.
  okL <- freshLabel "pap"
  joinL <- freshLabel "pap.join"
  cur0 <- curLabel
  -- a PAp shares pointer tag 7 with other kinds, so the tag alone doesn't
  -- identify it: the info pointer is compared too (a dependent load the
  -- tag check saved while PAp had its own tag; measured as noise)
  notPreds <-
    if lPtrTag layout /= 7
      then [cur0] <$ emit ("br i1 " <> notTag <> ", label %" <> joinL <> ", label %" <> okL)
      else do
        chkL <- freshLabel "pap.info"
        emit ("br i1 " <> notTag <> ", label %" <> joinL <> ", label %" <> chkL)
        startBlock chkL
        info <- loadFrom base "info" "i64" (0 :: Int)
        notInfo <- fresh "notpap"
        emit (notInfo <> " = icmp ne i64 " <> info <> ", " <> tshow (lInfo layout))
        emit ("br i1 " <> notInfo <> ", label %" <> joinL <> ", label %" <> okL)
        pure [cur0, chkL]
  startBlock okL
  arity <- loadFrom base "arity" "i64" (lFieldOffset layout (lPtrs layout + 2))
  cellA <- loadFrom base "cell" "i64" (lFieldOffset layout (lPtrs layout + 4))
  cellP <- fresh "cell.p"
  emit (cellP <> " = inttoptr i64 " <> cellA <> " to ptr")
  fnp0 <- fresh "fn"
  -- acquire: a module's pool entries are written before its cells (see
  -- MCode.readNativeCode)
  emit (fnp0 <> " = load atomic ptr, ptr " <> cellP <> " acquire, align 8")
  isNull <- fresh "isnull"
  emit (isNull <> " = icmp eq ptr " <> fnp0 <> ", null")
  -- the segment's arrays are the closure's own fields
  useg <- loadFrom base "useg" "i64" (lFieldOffset layout 2)
  bseg <- loadFrom base "bseg" "i64" (lFieldOffset layout 3)
  count <- loadFrom bseg "count" "i64" (8 * rPtrsCount rts)
  need <- fresh "need"
  emit (need <> " = add i64 " <> count <> ", " <> tshow n)
  wrong <- fresh "wrong"
  emit (wrong <> " = icmp ne i64 " <> arity <> ", " <> need)
  -- The captured arguments go to slots fp + from + 1 .. fp + from + count
  -- ('copyCaptured'), so those must exist: fp + from + count + 1 < stack
  -- size, the interpreter's slack. The static part (from) is covered by the
  -- entry check through 'fpPlus'; the count is only known here. Measured
  -- from %fp and the copy's own base, not from %fpb, the function's: a call
  -- in a deep frame writes that much higher.
  -- The callee checks its own frame.
  top <- fresh "top"
  emit (top <> " = add i64 %fp, " <> tshow (from + 1))
  limit <- fresh "limit"
  emit (limit <> " = add i64 " <> top <> ", " <> count)
  noRoom <- fresh "noroom"
  emit (noRoom <> " = icmp sge i64 " <> limit <> ", %stack.size")
  bad0 <- fresh "bad"
  emit (bad0 <> " = or i1 " <> isNull <> ", " <> wrong)
  bad <- fresh "bad"
  emit (bad <> " = or i1 " <> bad0 <> ", " <> noRoom)
  emit ("br label %" <> joinL)
  startBlock joinL
  let notEntries v = intercalateT ", " (D.fromList ["[ " <> v <> ", %" <> l <> " ]" | l <- notPreds])
  skip0 <- fresh "skip"
  emit (skip0 <> " = phi i1 " <> notEntries "true" <> ", [ " <> bad <> ", %" <> okL <> " ]")
  fnp <- fresh "fn"
  emit (fnp <> " = phi ptr " <> notEntries "null" <> ", [ " <> fnp0 <> ", %" <> okL <> " ]")
  usegR <- fresh "cap.u"
  emit (usegR <> " = phi i64 " <> notEntries "0" <> ", [ " <> useg <> ", %" <> okL <> " ]")
  bsegR <- fresh "cap.b"
  emit (bsegR <> " = phi i64 " <> notEntries "0" <> ", [ " <> bseg <> ", %" <> okL <> " ]")
  countR <- fresh "cap.n"
  emit (countR <> " = phi i64 " <> notEntries "0" <> ", [ " <> count <> ", %" <> okL <> " ]")
  modify' (\st -> st {gsCaptured = Just $! Captured usegR bsegR countR})
  skip <-
    if envStressCallee env
      then do
        fire <- stressFire env oStressCalleeLeft oStressCallee
        sk <- fresh "skip"
        emit (sk <> " = or i1 " <> skip0 <> ", " <> fire)
        pure sk
      else pure skip0
  pure (Pair fnp skip)

-- | Copies the captured arguments left by 'closureCallee' to the slots
-- above frame offset @from@, as @dumpSeg@ does, and gives the register
-- holding the resulting stack pointer. Marks the high-water mark, since
-- the count isn't static.
copyCaptured :: FnEnv -> Int -> Gen Text
copyCaptured fe from = do
  let env = feEnv fe
      rts = envRts env
  Captured useg bseg count <-
    gets gsCaptured >>= \case
      Just c -> pure c
      Nothing -> error "copyCaptured: no closure examined"
  modify' (\st -> st {gsCaptured = Nothing})
  cur <- curLabel
  headL <- freshLabel "cp.head"
  bodyL <- freshLabel "cp.body"
  -- the back edge's own block: the body may end in another block than it
  -- starts in (the write barrier, 'pushOld', branches), and the phi names
  -- the block the edge comes from
  latchL <- freshLabel "cp.latch"
  endL <- freshLabel "cp.end"
  fromR <- fpPlus from
  emit ("br label %" <> headL)
  startBlock headL
  k <- fresh "k"
  k1 <- fresh "k"
  emit (k <> " = phi i64 [ 0, %" <> cur <> " ], [ " <> k1 <> ", %" <> latchL <> " ]")
  done <- fresh "done"
  emit (done <> " = icmp eq i64 " <> k <> ", " <> count)
  emit ("br i1 " <> done <> ", label %" <> endL <> ", label %" <> bodyL)
  startBlock bodyL
  -- element k of each array goes to slot from + 1 + k
  ui <- fresh "ui"
  emit (ui <> " = add i64 " <> k <> ", " <> tshow (rBytesHeader rts))
  ua <- fresh "ua"
  emit (ua <> " = inttoptr i64 " <> useg <> " to ptr")
  up <- fresh "up"
  emit (up <> " = getelementptr i64, ptr " <> ua <> ", i64 " <> ui)
  u <- fresh "u"
  emit (u <> " = load i64, ptr " <> up)
  bi <- fresh "bi"
  emit (bi <> " = add i64 " <> k <> ", " <> tshow (rPtrsHeader rts))
  ba <- fresh "ba"
  emit (ba <> " = inttoptr i64 " <> bseg <> " to ptr")
  bp <- fresh "bp"
  emit (bp <> " = getelementptr ptr, ptr " <> ba <> ", i64 " <> bi)
  b <- fresh "b"
  emit (b <> " = load ptr, ptr " <> bp)
  slot <- fresh "slot"
  emit (slot <> " = add i64 " <> fromR <> ", " <> k)
  slot1 <- fresh "slot"
  emit (slot1 <> " = add i64 " <> slot <> ", 1")
  dstU <- fresh "ua"
  ustk <- stackReg "%ustk"
  emit (dstU <> " = getelementptr i64, ptr " <> ustk <> ", i64 " <> slot1)
  emit ("store i64 " <> u <> ", ptr " <> dstU)
  dstB <- fresh "ba"
  bstk <- stackReg "%bstk"
  emit (dstB <> " = getelementptr ptr, ptr " <> bstk <> ", i64 " <> slot1)
  pushOld fe [dstB]
  emit ("store ptr " <> b <> ", ptr " <> dstB)
  emit ("br label %" <> latchL)
  startBlock latchL
  emit (k1 <> " = add i64 " <> k <> ", 1")
  emit ("br label %" <> headL)
  startBlock endL
  top <- fresh "top"
  emit (top <> " = add i64 " <> fromR <> ", " <> count)
  -- the high-water mark for card marking on return
  markWritten env top
  pure top

-- ---------------------------------------------------------------------------
-- Instructions

litSupported :: MLit -> Bool
litSupported = \case
  MI _ -> True
  MN _ -> True
  MC _ -> True
  MD _ -> True
  _ -> False

prim1Supported :: Prim1 -> Bool
prim1Supported op =
  op
    `elem` [ DECI,
             DECN,
             INCI,
             INCN,
             NEGI,
             COMN,
             COMI,
             TRNC,
             SGNI,
             LZRO,
             TZRO,
             POPC,
             ITOF,
             NTOF,
             ABSF,
             CEIL,
             FLOR,
             TRNF,
             RNDF,
             EXPF,
             LOGF,
             SQRT,
             COSF,
             SINF,
             TANF,
             COSH,
             SINH,
             TANH,
             ACOS,
             ASIN,
             ATAN,
             ASNH,
             ACSH,
             ATNH
           ]

prim2Supported :: Prim2 -> Bool
prim2Supported op =
  op
    `elem` [ ADDI,
             SUBI,
             MULI,
             DIVI,
             MODI,
             EQLI,
             NEQI,
             LEQI,
             LESI,
             ANDI,
             IORI,
             XORI,
             SHLI,
             SHRI,
             ADDN,
             SUBN,
             MULN,
             DIVN,
             MODN,
             EQLN,
             NEQN,
             LEQN,
             LESN,
             ANDN,
             IORN,
             XORN,
             SHLN,
             SHRN,
             DRPN,
             POWI,
             POWN,
             CAST,
             ADDF,
             SUBF,
             MULF,
             DIVF,
             EQLF,
             NEQF,
             LEQF,
             LESF,
             MINF,
             MAXF,
             POWF,
             LOGB,
             ATN2
           ]

-- | Whether 'genInstr' has native code for an instruction (at least a fast
-- path), as opposed to calling out for it every time. Must agree with the
-- cases of 'genInstr'; the estimate of what compiling a function saves
-- relies on it (see JIT.Estimate).
-- | The Text and Bytes foreign functions with native versions (see "The
-- rest of Text and Bytes" in jit_rt.c).
textForeign, bytesForeign :: [ForeignFunc]
textForeign = [Text_repeat, Text_reverse, Text_toUppercase, Text_toLowercase, Text_toUtf8, Text_fromUtf8_impl_v3, Char_toText]
bytesForeign =
  [ Bytes_decodeNat16be,
    Bytes_decodeNat16le,
    Bytes_decodeNat32be,
    Bytes_decodeNat32le,
    Bytes_decodeNat64be,
    Bytes_decodeNat64le,
    Bytes_encodeNat16be,
    Bytes_encodeNat16le,
    Bytes_encodeNat32be,
    Bytes_encodeNat32le,
    Bytes_encodeNat64be,
    Bytes_encodeNat64le,
    Bytes_read,
    Bytes_read16be,
    Bytes_read16le,
    Bytes_read32be,
    Bytes_read32le,
    Bytes_read64be,
    Bytes_read64le,
    Bytes_toBase16,
    Bytes_toBase32,
    Bytes_toBase64,
    Bytes_toBase64UrlUnpadded,
    Bytes_fromBase16,
    Bytes_fromBase32,
    Bytes_fromBase64,
    Bytes_fromBase64UrlUnpadded
  ]

-- | The width in bytes and endianness (1 for big) of the Bytes number functions.
decodeNatKind, encodeNatKind, readKind :: ForeignFunc -> Maybe (Pair Int Int)
decodeNatKind = \case
  Bytes_decodeNat16be -> Just (Pair 2 1)
  Bytes_decodeNat16le -> Just (Pair 2 0)
  Bytes_decodeNat32be -> Just (Pair 4 1)
  Bytes_decodeNat32le -> Just (Pair 4 0)
  Bytes_decodeNat64be -> Just (Pair 8 1)
  Bytes_decodeNat64le -> Just (Pair 8 0)
  _ -> Nothing
encodeNatKind = \case
  Bytes_encodeNat16be -> Just (Pair 2 1)
  Bytes_encodeNat16le -> Just (Pair 2 0)
  Bytes_encodeNat32be -> Just (Pair 4 1)
  Bytes_encodeNat32le -> Just (Pair 4 0)
  Bytes_encodeNat64be -> Just (Pair 8 1)
  Bytes_encodeNat64le -> Just (Pair 8 0)
  _ -> Nothing
readKind = \case
  Bytes_read -> Just (Pair 1 1)
  Bytes_read16be -> Just (Pair 2 1)
  Bytes_read16le -> Just (Pair 2 0)
  Bytes_read32be -> Just (Pair 4 1)
  Bytes_read32le -> Just (Pair 4 0)
  Bytes_read64be -> Just (Pair 8 1)
  Bytes_read64le -> Just (Pair 8 0)
  _ -> Nothing

-- | The base of the Bytes encoding functions: 16, 32, 64, or 65 for base 64
-- with the URL alphabet and no padding.
toBaseKind, fromBaseKind :: ForeignFunc -> Maybe Int
toBaseKind = \case
  Bytes_toBase16 -> Just 16
  Bytes_toBase32 -> Just 32
  Bytes_toBase64 -> Just 64
  Bytes_toBase64UrlUnpadded -> Just 65
  _ -> Nothing
fromBaseKind = \case
  Bytes_fromBase16 -> Just 16
  Bytes_fromBase32 -> Just 32
  Bytes_fromBase64 -> Just 64
  Bytes_fromBase64UrlUnpadded -> Just 65
  _ -> Nothing

instrNative :: Switches -> GInstr comb -> Bool
instrNative sw = \case
  Lit _ -> True
  Pack {} -> True
  PackWide {} -> True
  Box _ -> True
  RecPack {} -> swRecords sw
  RecUnpack {} -> swRecords sw
  RecSet {} -> swRecords sw
  -- VALU is native only as the first half of Universal.murmurHashUntyped
  -- (see genInstr); on its own it is a call-out, which the estimate accepts
  Prim1 op _ -> prim1Supported op || op `elem` [REFR, REFN, TIKR, RRFC, VALU, NOTB, SIZS, VWLS, VWRS, SIZT, SIZB, FLTB, UCNS, USNC, ITOT, NTOT, FTOT, TTOI, TTON, TTOF, PAKT, UPKT, PAKB, UPKB]
  Prim2 op _ _ -> prim2Supported op || op `elem` [REFW, EQLU, LEQU, LESU, CMPU, ANDB, IORB, CONS, SNOC, IDXS, CATS, TAKS, DRPS, SPLL, SPLR, CATT, TAKT, DRPT, EQLT, CATB, TAKB, DRPB, IDXB, IXOT, IXOB, LEQT, LEST]
  Seq _ -> True
  RefCAS {} -> True
  ForeignCall _ f _ -> f `elem` ([MutableArray_size, MutableArray_read, MutableArray_write, ImmutableArray_size, ImmutableArray_read, Universal_murmurHashUntyped] <> textForeign <> bytesForeign) || isJust (arrayForeign f) || isJust (ptrForeign f) || isJust (loopCon f) || f == Loop_capture
  -- (up to four arguments; more is rare, and then it is a call-out)
  Name r _ -> case r of Dyn _ -> False; _ -> True
  -- storing an affine handler's next state (see 'genInstr'); with the
  -- environment update it is the interpreter's
  SetAff False _ _ -> swRequests sw
  _ -> False

-- | 'instrNative' for an instruction in its section: an affine handler's
-- @InLocal@ is native (a no-op) when the rest of its case can't tell the
-- environment wasn't switched, see 'localUnobserved'.
instrNativeIn :: Switches -> GInstr (RComb Val) -> MSection -> Bool
instrNativeIn sw i rest =
  instrNative sw i || case i of
    InLocal _ -> swRequests sw && (localUnobserved rest || swLocalObserving sw)
    _ -> False

-- | What the settings turn on in the generator, for the predicates above,
-- which the estimator asks without a function environment in reach.
data Switches = Switches
  { -- | ability requests and the affine handler instructions are generated
    -- (off under @UNISON_JIT_DISABLE=requests@)
    swRequests :: !Bool,
    -- | the record instructions are generated (off under
    -- @UNISON_JIT_DISABLE=records@)
    swRecords :: !Bool,
    -- | the observing form of @InLocal@ is generated (see 'genInLocal'):
    -- its Local frame record is written by the exit routine, which the
    -- generated write-back blocks of @UNISON_JIT_EXITS=blocks@ don't have
    swLocalObserving :: !Bool
  }

switches :: Config -> Switches
switches cfg = Switches requests ("records" `notElem` disabled cfg) (requests && exitCall cfg)
  where
    requests = "requests" `notElem` disabled cfg

-- | Whether a section, the rest of an affine handler's case after its
-- @InLocal@, can run without the environment switch the instruction makes
-- in the interpreter. The switch is observed by requests, @Reset@,
-- @Capture@, @Discard@, @SetAff@ with the environment update, raising an
-- exception (a failing foreign call, @THRO@), and by any exit that resumes
-- the interpreter ahead of one of those. So: straight-line code to the
-- @Yield@, made of literals, constructors, partial applications of known
-- functions, the handler's own state update, and the native primitives,
-- none of which look at the environment. Even an exit in such a body (a
-- lazy field found by a @Pack@, say) is harmless: the interpreter finishes
-- the case in the requester's environment, which nothing left in it reads,
-- and the @Yield@ pops the requester's frame, which is what the @Local@
-- frame would have left it with.
localUnobserved :: MSection -> Bool
localUnobserved = \case
  Yield _ -> True
  Ins i rest -> harmless i && localUnobserved rest
  _ -> False
  where
    harmless = \case
      Lit _ -> True
      Pack {} -> True
      PackWide {} -> True
      Box _ -> True
      RecPack {} -> True
      RecUnpack {} -> True
      RecSet {} -> True
      Name r _ -> case r of Dyn _ -> False; _ -> True
      SetAff False _ _ -> True
      Prim1 op _ -> prim1Supported op
      Prim2 op _ _ -> prim2Supported op
      _ -> False

-- | An affine handler's @InLocal@ when the rest of the case observes the
-- environment (a request of its own, a call): the switch the interpreter
-- makes, reproduced. The helper builds the case's environment (@HEnv@ of
-- the @Affine@ closure's @aenv@ and the empty @denv@); the old one goes
-- in a register and the new one in @Ctx@, where every request site reads
-- it, and the switch count goes up. The rest of the case is generated
-- with the switch in force ('feLocal'): its @Yield@ switches back
-- ('endLocal'), and every exit or unwind before that writes a @Local@
-- frame record with the old environment ('joinCall'), so the interpreter
-- continues as it would after its own @InLocal@, with the current
-- environment it reads back from the trampoline. The slow path is a
-- call-out: the interpreter runs the instruction and the rest of the case
-- re-enters with the @Local@ frame in @K@. Taken when the helper refuses
-- the closure, or when as many switches are in force as the out-area that
-- an exit hands their environments back in has room for.
genInLocal :: FnEnv -> Int -> Int -> MSection -> MSection -> Gen ()
genInLocal fe d i rest sect = do
  let env = feEnv fe
  slow <- callOutExit True fe d (InLocal i) sect
  nla <- ctxField env oNLocals
  nl <- fresh "nlocals"
  emit (nl <> " = load i64, ptr " <> nla)
  full <- fresh "full"
  emit (full <> " = icmp sge i64 " <> nl <> ", " <> tshow nativeLocals)
  branchIf "local" full slow
  aff <- loadB (d - i)
  h <- fresh "local"
  emit (h <> " = call ptr @unison_jit_local_env(ptr %ctx, ptr " <> aff <> ")")
  miss <- fresh "miss"
  emit (miss <> " = icmp eq ptr " <> h <> ", null")
  branchIf "local" miss slow
  ha <- ctxField env oHenv
  h0 <- fresh "henv0"
  emit (h0 <> " = load ptr, ptr " <> ha)
  emit ("store ptr " <> h <> ", ptr " <> ha)
  nl' <- fresh "nlocals"
  emit (nl' <> " = add i64 " <> nl <> ", 1")
  emit ("store i64 " <> nl' <> ", ptr " <> nla)
  genSection fe {feLocal = Just (Local h0 (D.size (feEnclosing fe)))} d rest

-- | Switches in force at once that an exit can hand back; must match
-- UNISON_JIT_LOCALS in jit_rt.h.
nativeLocals :: Int
nativeLocals = 32

-- | The end of an environment switch, at the case's @Yield@: the old
-- environment goes back into @Ctx@ and the switch count down.
endLocal :: FnEnv -> Gen ()
endLocal fe = forM_ (feLocal fe) $ \lo -> do
  let env = feEnv fe
  ha <- ctxField env oHenv
  emit ("store ptr " <> loHenv0 lo <> ", ptr " <> ha)
  nla <- ctxField env oNLocals
  nl <- fresh "nlocals"
  emit (nl <> " = load i64, ptr " <> nla)
  nl' <- fresh "nlocals"
  emit (nl' <> " = add i64 " <> nl <> ", -1")
  emit ("store i64 " <> nl' <> ", ptr " <> nla)

-- | An instruction at depth @d@; continues with the depth after it.
genInstr :: FnEnv -> Int -> GInstr (RComb Val) -> MSection -> (Int -> Gen ()) -> Gen ()
genInstr fe d instr sect k =
  modify' (\s -> s {gsWhere = UT.pack (prettyIns instr "") <> " (depth " <> tshow d <> ")"}) >> case instr of
    Lit l | litSupported l -> do
      let !(Pair u tag) = case l of
            MI i -> Pair (tshow i) (feTagInt fe)
            MN n -> Pair (tshow (fromIntegral n :: Int64)) (feTagNat fe)
            MC c -> Pair (tshow (ord c)) (feTagChar fe)
            MD x -> Pair (tshow (fromIntegral (castDoubleToWord64 x) :: Int64)) (feTagFloat fe)
            _ -> error "unreachable"
      storeU (d + 1) u
      storeB (d + 1) tag
      k (d + 1)
    -- boxed literals and constructors without fields are pool constants
    Lit l | Just ix <- Map.lookup (KeyLit l) (envPool (feEnv fe)) -> do
      poolConstant fe d ix
      k (d + 1)
    Pack t ZArgs | Just ix <- Map.lookup (KeyEnum t) (envPool (feEnv fe)) -> do
      poolConstant fe d ix
      k (d + 1)
    Pack t args
      | Just fields <- packFields fe d args -> do
          slow <- exitBlock fe d (Resume (feCix fe) sect)
          genPack fe d t fields slow
          k (d + 1)
    -- an unboxed constructor: the packed tag and its witness in the value
    -- slot on top, the fields in the slots below (Unison.Runtime.Wide)
    PackWide (PackedTag t) _ args -> do
      vals <- loadSources (argSources fe d args)
      let n = D.size vals
          w = wideWidth
      wp <- witnessClosure n
      storeU (d + w) (tshow t)
      storeB (d + w) wp
      iforM_ vals $ \j (Pair u b) -> do
        storeU (d + w - 1 - j) u
        storeB (d + w - 1 - j) b
      -- the field slots a smaller constructor leaves unused get the witness
      -- too: every slot up to the depth is written (see 'padResults')
      forM_ [n .. w - 2] $ \j -> do
        storeU (d + w - 1 - j) "0"
        storeB (d + w - 1 - j) wp
      k (d + w)
    -- boxing a wide variable in place: an ordinary value needs nothing; a
    -- witness (one of the pool's, compared by pointer: their shared info
    -- pointer would not do, since the type tags of unboxed numbers have it
    -- too) is replaced by the object it stands for
    Box i -> do
      plain <- gets (IS.member (d - i) . gsPlain)
      if plain
        then k d
        else do
          p <- loadB (d - i)
          slow <- exitBlock fe d (Resume (feCix fe) sect)
          done <- freshLabel "boxed"
          boxL <- freshLabel "box"
          -- which witness, if any: the field count is the index of the one the
          -- pointer equals
          tests <- forM [0 .. wideK] $ \n -> do
            wp <- witnessClosure n
            is <- fresh "is.w"
            emit (is <> " = icmp eq ptr " <> p <> ", " <> wp)
            pure is
          let (test0, testsN) = case tests of
                t : ts -> (t, ts)
                [] -> ("false", [])
          anyW <- foldM (\acc is -> do r <- fresh "witness"; emit (r <> " = or i1 " <> acc <> ", " <> is); pure r) test0 testsN
          n <- foldM (\acc (j, is) -> do r <- fresh "n"; emit (r <> " = select i1 " <> is <> ", i64 " <> tshow j <> ", i64 " <> acc); pure r) "0" (zip [1 :: Int ..] testsN)
          emit ("br i1 " <> anyW <> ", label %" <> boxL <> ", label %" <> done <> unlikely)
          startBlock boxL
          tagw <- loadU (d - i)
          fields <- forM [1 .. wideK] $ \j -> Pair <$> loadU (d - i - j) <*> loadB (d - i - j)
          r <- fresh "boxed"
          emit (r <> " = call ptr @" <> boxHelperName <> "(ptr %ctx, ptr %pool, i64 " <> tagw <> ", i64 " <> n <> foldMap (\(Pair u b) -> ", i64 " <> u <> ", ptr " <> b) fields <> ")")
          isNull <- fresh "unboxed"
          emit (isNull <> " = icmp eq ptr " <> r <> ", null")
          okL <- freshLabel "boxed.ok"
          emit ("br i1 " <> isNull <> ", label %" <> slow <> ", label %" <> okL <> unlikely)
          startBlock okL
          storeU (d - i) "-1"
          storeB (d - i) r
          emit ("br label %" <> done)
          startBlock done
          k d
    -- a record literal: built from the pool's empty record of its shape
    RecPack shape args
      | enabled fe "records",
        Just protoIx <- Map.lookup (KeyRecord shape) (envPool (feEnv fe)) -> do
          slow <- exitBlock fe d (Resume (feCix fe) sect)
          genRecPack fe d protoIx (argSources fe d args) slow
          k (d + 1)
    -- a record pattern, or a field read: the named fields are pushed
    RecUnpack fields i | enabled fe "records" -> do
      slow <- exitBlock fe d (Resume (feCix fe) sect)
      genRecUnpack fe d i (V.toList fields) slow
      k (d + V.length fields)
    -- a field update: a copy with one slot replaced, by the C helper, which
    -- gives null for anything that isn't a record with that field
    RecSet (FieldRef f) (VArg2 ri vi) | enabled fe "records" -> do
      slow <- exitBlock fe d (Resume (feCix fe) sect)
      rec <- loadB (d - ri)
      u <- loadU (d - vi)
      b <- loadB (d - vi)
      r <- fresh "rec"
      emit (r <> " = call ptr @unison_jit_rec_set(ptr %ctx, ptr " <> rec <> ", i64 " <> tshow f <> ", i64 " <> u <> ", ptr " <> b <> ")")
      miss <- fresh "miss"
      emit (miss <> " = icmp eq ptr " <> r <> ", null")
      branchIf "recset" miss slow
      storeU (d + 1) "-1"
      storeB (d + 1) r
      k (d + 1)
    -- An affine handler's switch to its own environment: nothing left in
    -- the case can tell (see 'localUnobserved'), so nothing is done; the
    -- interpreter's Local frame would only restore what was never changed.
    InLocal _ | enabled fe "requests", Ins _ rest <- sect, localUnobserved rest -> k d
    -- The handler's next state goes into the ref inside the Affine closure
    -- in slot i, through the runtime's barrier; the helper refuses anything
    -- that isn't an Affine closure, and the interpreter runs it then.
    SetAff False i j | enabled fe "requests" -> do
      slow <- callOutExit True fe d instr sect
      aff <- loadB (d - i)
      v <- loadB (d - j)
      r <- fresh "setaff"
      emit (r <> " = call i64 @unison_jit_set_aff(ptr %ctx, ptr " <> aff <> ", ptr " <> v <> ")")
      miss <- fresh "miss"
      emit (miss <> " = icmp eq i64 " <> r <> ", 0")
      branchIf "setaff" miss slow
      k d
    Prim1 op i | prim1Supported op -> do
      x <- loadU (d - i)
      genPrim1 fe d op x sect
      k (d + 1)
    Prim1 NOTB i -> do
      slow <- callOutExit True fe d instr sect
      c <- loadBoolean fe (d - i) slow
      r <- fresh "not"
      emit (r <> " = xor i1 " <> c <> ", true")
      resultBool fe d r
      k (d + 1)
    Prim2 op i j | op `elem` [ANDB, IORB] -> do
      slow <- callOutExit True fe d instr sect
      x <- loadBoolean fe (d - i) slow
      y <- loadBoolean fe (d - j) slow
      r <- fresh "bool"
      emit (r <> " = " <> (if op == ANDB then "and" else "or") <> " i1 " <> x <> ", " <> y)
      resultBool fe d r
      k (d + 1)
    Prim1 REFR i | enabled fe "ref" -> do
      genRefRead fe d (d - i) instr sect
      k (d + 1)
    -- A partial application: a function value with the arguments added.
    -- Of a known function, whose closure is in the pool: built in place
    -- ('genNameInline'). Of a function value on the stack: a copy made by
    -- a C helper, with the arguments passed on the Unison stack
    -- ('genNameStack'). Any number of arguments either way.
    Name (MCode.Env cix comb) args
      | enabled fe "name",
        Comb info _ <- unRComb comb,
        Just ix <- Map.lookup (KeyComb cix info) (envPool (feEnv fe)) -> do
          genNameInline fe d ix (argSources fe d args)
          k (d + 1)
    Name (Stk i) args
      | enabled fe "name" -> do
          slow <- callOutExit True fe d instr sect
          f <- loadB (d - i)
          genNameStack fe d slow f (argSources fe d args)
          k (d + 1)
    -- Lists: C helpers that are ports of the Haskell operations (see "Lists"
    -- in jit_rt.c). They handle every list; the slow path is only for a
    -- closure that isn't one.
    Prim1 SIZS i | enabled fe "list" -> do
      slow <- callOutExit True fe d instr sect
      l <- loadB (d - i)
      n <- fresh "size"
      emit (n <> " = call i64 @unison_jit_list_size(ptr " <> l <> ")")
      miss <- fresh "miss"
      emit (miss <> " = icmp slt i64 " <> n <> ", 0")
      branchIf "list" miss slow
      result fe d (feTagNat fe) n
      k (d + 1)
    Prim1 op i
      | enabled fe "list",
        op == VWLS || op == VWRS,
        Just emptyIx <- Map.lookup (KeyEnum TT.seqViewEmptyTag) (envPool (feEnv fe)) -> do
          let PackedTag elemTag = TT.seqViewElemTag
          slow <- callOutExit True fe d instr sect
          l <- loadB (d - i)
          e <- poolValue emptyIx
          listHelper d slow ("@unison_jit_list_view(ptr %ctx, ptr " <> l <> ", ptr " <> e <> ", i64 " <> tshow elemTag <> ", i64 " <> (if op == VWLS then "1" else "0") <> ")")
          k (d + 1)
    Prim2 op i j
      | enabled fe "list",
        op == CONS || op == SNOC -> do
          -- cons takes the element first, snoc the list
          let !(Pair kl kx) = if op == CONS then Pair (d - j) (d - i) else Pair (d - i) (d - j)
          slow <- callOutExit True fe d instr sect
          l <- loadB kl
          u <- loadU kx
          b <- loadB kx
          listHelper d slow ("@unison_jit_list_push(ptr %ctx, ptr " <> l <> ", i64 " <> u <> ", ptr " <> b <> ", i64 " <> (if op == CONS then "1" else "0") <> ")")
          k (d + 1)
    Prim2 op i j
      | enabled fe "list",
        op == TAKS || op == DRPS -> do
          slow <- callOutExit True fe d instr sect
          n <- loadU (d - i)
          l <- loadB (d - j)
          listHelper d slow ("@unison_jit_list_cut(ptr %ctx, ptr " <> l <> ", i64 " <> n <> ", i64 " <> (if op == TAKS then "1" else "0") <> ")")
          k (d + 1)
    Prim2 op i j
      | enabled fe "list",
        op == SPLL || op == SPLR,
        Just emptyIx <- Map.lookup (KeyEnum TT.seqViewEmptyTag) (envPool (feEnv fe)) -> do
          let PackedTag elemTag = TT.seqViewElemTag
          slow <- callOutExit True fe d instr sect
          n <- loadU (d - i)
          l <- loadB (d - j)
          e <- poolValue emptyIx
          listHelper d slow ("@unison_jit_list_split(ptr %ctx, ptr " <> l <> ", i64 " <> n <> ", ptr " <> e <> ", i64 " <> tshow elemTag <> ", i64 " <> (if op == SPLL then "1" else "0") <> ")")
          k (d + 1)
    Prim2 CATS i j | enabled fe "list" -> do
      slow <- callOutExit True fe d instr sect
      x <- loadB (d - i)
      y <- loadB (d - j)
      listHelper d slow ("@unison_jit_list_append(ptr %ctx, ptr " <> x <> ", ptr " <> y <> ")")
      k (d + 1)
    -- A list literal: the elements are added one at a time to a deque that
    -- is wrapped at the end. The only slow path is an untagged element.
    Seq args | enabled fe "list" -> do
      vals <- loadSources (argSources fe d args)
      slow <- exitBlock fe d (Resume (feCix fe) sect)
      requireTagged slow (fmap (\(Pair _ b) -> b) vals)
      let add acc (Pair u b) = do
            r <- fresh "lit"
            emit (r <> " = call ptr @unison_jit_list_lit(ptr %ctx, ptr " <> acc <> ", i64 " <> u <> ", ptr " <> b <> ")")
            pure r
      acc <- foldM add "null" vals
      r <- fresh "list"
      emit (r <> " = call ptr @unison_jit_list_wrap(ptr %ctx, ptr " <> acc <> ")")
      storeU (d + 1) "-1"
      storeB (d + 1) r
      k (d + 1)
    -- Text: the same arrangement (see "Text" in jit_rt.c). The helpers handle
    -- every text; the slow path is only for a closure that isn't one.
    Prim1 SIZT i | enabled fe "text" -> do
      slow <- callOutExit True fe d instr sect
      t <- loadB (d - i)
      n <- fresh "size"
      emit (n <> " = call i64 @unison_jit_text_size(ptr " <> t <> ")")
      miss <- fresh "miss"
      emit (miss <> " = icmp slt i64 " <> n <> ", 0")
      branchIf "text" miss slow
      result fe d (feTagNat fe) n
      k (d + 1)
    Prim2 CATT i j | enabled fe "text" -> do
      slow <- callOutExit True fe d instr sect
      x <- loadB (d - i)
      y <- loadB (d - j)
      listHelper d slow ("@unison_jit_text_append(ptr %ctx, ptr " <> x <> ", ptr " <> y <> ")")
      k (d + 1)
    Prim2 op i j
      | enabled fe "text",
        op == TAKT || op == DRPT -> do
          slow <- callOutExit True fe d instr sect
          n <- loadU (d - i)
          t <- loadB (d - j)
          listHelper d slow ("@unison_jit_text_cut(ptr %ctx, ptr " <> t <> ", i64 " <> n <> ", i64 " <> (if op == TAKT then "1" else "0") <> ")")
          k (d + 1)
    Prim2 EQLT i j | enabled fe "text" -> do
      slow <- callOutExit True fe d instr sect
      x <- loadB (d - i)
      y <- loadB (d - j)
      r <- fresh "eq"
      emit (r <> " = call i64 @unison_jit_text_eq(ptr " <> x <> ", ptr " <> y <> ")")
      miss <- fresh "miss"
      emit (miss <> " = icmp slt i64 " <> r <> ", 0")
      branchIf "text" miss slow
      c <- fresh "bool"
      emit (c <> " = icmp ne i64 " <> r <> ", 0")
      resultBool fe d c
      k (d + 1)
    -- Bytes: the same rope with chunks of bytes and the same helpers (see
    -- "Ropes" in jit_rt.c), plus Bytes.at and Bytes.flatten.
    Prim1 SIZB i | enabled fe "bytes" -> do
      slow <- callOutExit True fe d instr sect
      b <- loadB (d - i)
      n <- fresh "size"
      emit (n <> " = call i64 @unison_jit_bytes_size(ptr " <> b <> ")")
      miss <- fresh "miss"
      emit (miss <> " = icmp slt i64 " <> n <> ", 0")
      branchIf "bytes" miss slow
      result fe d (feTagNat fe) n
      k (d + 1)
    Prim1 FLTB i | enabled fe "bytes" -> do
      slow <- callOutExit True fe d instr sect
      b <- loadB (d - i)
      listHelper d slow ("@unison_jit_bytes_flatten(ptr %ctx, ptr " <> b <> ")")
      k (d + 1)
    Prim2 CATB i j | enabled fe "bytes" -> do
      slow <- callOutExit True fe d instr sect
      x <- loadB (d - i)
      y <- loadB (d - j)
      listHelper d slow ("@unison_jit_bytes_append(ptr %ctx, ptr " <> x <> ", ptr " <> y <> ")")
      k (d + 1)
    Prim2 op i j
      | enabled fe "bytes",
        op == TAKB || op == DRPB -> do
          slow <- callOutExit True fe d instr sect
          n <- loadU (d - i)
          b <- loadB (d - j)
          listHelper d slow ("@unison_jit_bytes_cut(ptr %ctx, ptr " <> b <> ", i64 " <> n <> ", i64 " <> (if op == TAKB then "1" else "0") <> ")")
          k (d + 1)
    Prim2 IDXB i j
      | enabled fe "bytes",
        Just noneIx <- Map.lookup (KeyEnum TT.noneTag) (envPool (feEnv fe)) -> do
          let PackedTag someTag = TT.someTag
          slow <- callOutExit True fe d instr sect
          ix <- loadU (d - i)
          b <- loadB (d - j)
          none <- poolValue noneIx
          listHelper d slow ("@unison_jit_bytes_index(ptr %ctx, ptr " <> b <> ", i64 " <> ix <> ", ptr " <> none <> ", i64 " <> tshow someTag <> ", ptr " <> feTagNat fe <> ")")
          k (d + 1)
    -- The rest of Text and Bytes (see that section of jit_rt.c): uncons and
    -- unsnoc, numbers to and from text, pack and unpack, indexOf, the
    -- orderings, and the foreign functions. A helper answers "not handled"
    -- for a form it doesn't decide, and the call-out does it.
    Prim1 op i
      | enabled fe "text",
        op == UCNS || op == USNC,
        Just noneIx <- Map.lookup (KeyEnum TT.noneTag) (envPool (feEnv fe)),
        Just unitIx <- Map.lookup (KeyEnum TT.unitTag) (envPool (feEnv fe)) -> do
          let PackedTag someTag = TT.someTag
              PackedTag pairTag = TT.pairTag
          slow <- callOutExit True fe d instr sect
          t <- loadB (d - i)
          none <- poolValue noneIx
          unit <- poolValue unitIx
          listHelper d slow ("@unison_jit_text_uncons(ptr %ctx, ptr " <> t <> ", ptr " <> none <> ", i64 " <> tshow someTag <> ", i64 " <> tshow pairTag <> ", ptr " <> unit <> ", ptr " <> feTagChar fe <> ", i64 " <> (if op == UCNS then "1" else "0") <> ")")
          k (d + 1)
    Prim1 op i
      | enabled fe "text",
        op == ITOT || op == NTOT -> do
          n <- loadU (d - i)
          r <- fresh "text"
          emit (r <> " = call ptr @unison_jit_int_to_text(ptr %ctx, i64 " <> n <> ", i64 " <> (if op == ITOT then "1" else "0") <> ")")
          storeU (d + 1) "-1"
          storeB (d + 1) r
          k (d + 1)
    Prim1 FTOT i | enabled fe "text" -> do
      bits <- loadU (d - i)
      r <- fresh "text"
      emit (r <> " = call ptr @unison_jit_float_to_text(ptr %ctx, i64 " <> bits <> ")")
      storeU (d + 1) "-1"
      storeB (d + 1) r
      k (d + 1)
    Prim1 op i
      | enabled fe "text",
        op `elem` [TTOI, TTON, TTOF],
        Just noneIx <- Map.lookup (KeyEnum TT.noneTag) (envPool (feEnv fe)) -> do
          let PackedTag someTag = TT.someTag
              !(Pair tag kind) = case op of
                TTOI -> Pair (feTagInt fe) "0"
                TTON -> Pair (feTagNat fe) "1"
                _ -> Pair (feTagFloat fe) "2"
          slow <- callOutExit True fe d instr sect
          t <- loadB (d - i)
          none <- poolValue noneIx
          listHelper d slow ("@unison_jit_text_to_num(ptr %ctx, ptr " <> t <> ", ptr " <> none <> ", i64 " <> tshow someTag <> ", ptr " <> tag <> ", i64 " <> kind <> ")")
          k (d + 1)
    Prim1 PAKT i | enabled fe "text" -> do
      slow <- callOutExit True fe d instr sect
      l <- loadB (d - i)
      listHelper d slow ("@unison_jit_text_pack(ptr %ctx, ptr " <> l <> ", ptr " <> feTagChar fe <> ")")
      k (d + 1)
    Prim1 UPKT i | enabled fe "text" -> do
      slow <- callOutExit True fe d instr sect
      t <- loadB (d - i)
      listHelper d slow ("@unison_jit_text_unpack(ptr %ctx, ptr " <> t <> ", ptr " <> feTagChar fe <> ")")
      k (d + 1)
    Prim2 IXOT i j
      | enabled fe "text",
        Just noneIx <- Map.lookup (KeyEnum TT.noneTag) (envPool (feEnv fe)) -> do
          let PackedTag someTag = TT.someTag
          slow <- callOutExit True fe d instr sect
          x <- loadB (d - i)
          y <- loadB (d - j)
          none <- poolValue noneIx
          listHelper d slow ("@unison_jit_text_index_of(ptr %ctx, ptr " <> x <> ", ptr " <> y <> ", ptr " <> none <> ", i64 " <> tshow someTag <> ", ptr " <> feTagNat fe <> ")")
          k (d + 1)
    Prim2 op i j
      | enabled fe "text",
        op == LEQT || op == LEST -> do
          slow <- callOutExit True fe d instr sect
          x <- loadB (d - i)
          y <- loadB (d - j)
          r <- fresh "cmp"
          emit (r <> " = call i64 @unison_jit_text_cmp(ptr " <> x <> ", ptr " <> y <> ")")
          miss <- fresh "miss"
          emit (miss <> " = icmp eq i64 " <> r <> ", 2")
          branchIf "text" miss slow
          c <- fresh "bool"
          emit (c <> " = icmp " <> (if op == LEQT then "sle" else "slt") <> " i64 " <> r <> ", 0")
          resultBool fe d c
          k (d + 1)
    Prim1 PAKB i | enabled fe "bytes" -> do
      slow <- callOutExit True fe d instr sect
      l <- loadB (d - i)
      listHelper d slow ("@unison_jit_bytes_pack(ptr %ctx, ptr " <> l <> ", ptr " <> feTagNat fe <> ")")
      k (d + 1)
    Prim1 UPKB i | enabled fe "bytes" -> do
      slow <- callOutExit True fe d instr sect
      b <- loadB (d - i)
      listHelper d slow ("@unison_jit_bytes_unpack(ptr %ctx, ptr " <> b <> ", ptr " <> feTagNat fe <> ")")
      k (d + 1)
    Prim2 IXOB i j
      | enabled fe "bytes",
        Just noneIx <- Map.lookup (KeyEnum TT.noneTag) (envPool (feEnv fe)) -> do
          let PackedTag someTag = TT.someTag
          slow <- callOutExit True fe d instr sect
          x <- loadB (d - i)
          y <- loadB (d - j)
          none <- poolValue noneIx
          listHelper d slow ("@unison_jit_bytes_index_of(ptr %ctx, ptr " <> x <> ", ptr " <> y <> ", ptr " <> none <> ", i64 " <> tshow someTag <> ", ptr " <> feTagNat fe <> ")")
          k (d + 1)
    -- a builtin that makes a loop's node: the C helper makes it of the
    -- arguments (both halves of each), or declines for the call-out
    -- (Unison.Runtime.JIT.Loops)
    ForeignCall _ f args
      | enabled fe "loops",
        Just con <- loopCon f,
        srcs <- argSources fe d args,
        Just arity <- loopConArity con,
        length srcs == arity -> do
          slow <- callOutExit True fe d instr sect
          pairs <- forM (D.toList srcs) \s -> do
            b <- loadB s
            u <- loadU s
            pure ("ptr " <> b <> ", i64 " <> u)
          let padded = take 5 (pairs ++ repeat "ptr null, i64 0")
          listHelper d slow ("@unison_jit_loop_node(ptr %ctx, i64 " <> tshow con <> ", " <> intercalateT ", " (D.fromList padded) <> ")")
          k (d + 1)
    -- (the marker is only in the type: the same loop)
    ForeignCall _ Loop_capture args
      | enabled fe "loops",
        s :<| Empty <- argSources fe d args -> do
          u <- loadU s
          b <- loadB s
          storeU (d + 1) u
          storeB (d + 1) b
          k (d + 1)
    ForeignCall _ Text_repeat args
      | enabled fe "text",
        kn :<| kt :<| Empty <- argSources fe d args -> do
          slow <- callOutExit True fe d instr sect
          n <- loadU kn
          t <- loadB kt
          listHelper d slow ("@unison_jit_text_repeat(ptr %ctx, i64 " <> n <> ", ptr " <> t <> ")")
          k (d + 1)
    ForeignCall _ f args
      | enabled fe "text",
        f `elem` [Text_reverse, Text_toUppercase, Text_toLowercase, Text_toUtf8],
        kt :<| Empty <- argSources fe d args -> do
          slow <- callOutExit True fe d instr sect
          t <- loadB kt
          let call = case f of
                Text_reverse -> "@unison_jit_text_reverse(ptr %ctx, ptr " <> t <> ")"
                Text_toUppercase -> "@unison_jit_text_case(ptr %ctx, ptr " <> t <> ", i64 1)"
                Text_toLowercase -> "@unison_jit_text_case(ptr %ctx, ptr " <> t <> ", i64 0)"
                _ -> "@unison_jit_text_to_utf8(ptr %ctx, ptr " <> t <> ")"
          listHelper d slow call
          k (d + 1)
    ForeignCall _ Text_fromUtf8_impl_v3 args
      | enabled fe "text",
        kb :<| Empty <- argSources fe d args -> do
          let PackedTag rightTag = TT.rightTag
          slow <- callOutExit True fe d instr sect
          b <- loadB kb
          listHelper d slow ("@unison_jit_text_from_utf8(ptr %ctx, ptr " <> b <> ", i64 " <> tshow rightTag <> ")")
          k (d + 1)
    ForeignCall _ Char_toText args
      | enabled fe "text",
        kc :<| Empty <- argSources fe d args -> do
          c <- loadU kc
          r <- fresh "text"
          emit (r <> " = call ptr @unison_jit_char_to_text(ptr %ctx, i64 " <> c <> ")")
          storeU (d + 1) "-1"
          storeB (d + 1) r
          k (d + 1)
    ForeignCall _ f args
      | enabled fe "bytes",
        Just (Pair width be) <- decodeNatKind f,
        kb :<| Empty <- argSources fe d args,
        Just noneIx <- Map.lookup (KeyEnum TT.noneTag) (envPool (feEnv fe)),
        Just unitIx <- Map.lookup (KeyEnum TT.unitTag) (envPool (feEnv fe)) -> do
          let PackedTag someTag = TT.someTag
              PackedTag pairTag = TT.pairTag
          slow <- callOutExit True fe d instr sect
          b <- loadB kb
          none <- poolValue noneIx
          unit <- poolValue unitIx
          listHelper d slow ("@unison_jit_bytes_decode_nat(ptr %ctx, ptr " <> b <> ", i64 " <> tshow width <> ", i64 " <> tshow be <> ", ptr " <> none <> ", i64 " <> tshow someTag <> ", i64 " <> tshow pairTag <> ", ptr " <> unit <> ", ptr " <> feTagNat fe <> ")")
          k (d + 1)
    ForeignCall _ f args
      | enabled fe "bytes",
        Just (Pair width be) <- encodeNatKind f,
        kn :<| Empty <- argSources fe d args -> do
          n <- loadU kn
          r <- fresh "bytes"
          emit (r <> " = call ptr @unison_jit_bytes_encode_nat(ptr %ctx, i64 " <> n <> ", i64 " <> tshow width <> ", i64 " <> tshow be <> ")")
          storeU (d + 1) "-1"
          storeB (d + 1) r
          k (d + 1)
    ForeignCall _ f args
      | enabled fe "bytes",
        Just (Pair width be) <- readKind f,
        ki :<| kb :<| Empty <- argSources fe d args -> do
          slow <- callOutExit True fe d instr sect
          ix <- loadU ki
          b <- loadB kb
          ok <- fresh "ok"
          emit (ok <> " = call i64 @unison_jit_bytes_read_ok(ptr " <> b <> ", i64 " <> ix <> ", i64 " <> tshow width <> ")")
          miss <- fresh "miss"
          emit (miss <> " = icmp ne i64 " <> ok <> ", 1")
          branchIf "bytes" miss slow
          v <- fresh "read"
          emit (v <> " = call i64 @unison_jit_bytes_read_at(ptr " <> b <> ", i64 " <> ix <> ", i64 " <> tshow width <> ", i64 " <> tshow be <> ")")
          result fe d (feTagNat fe) v
          k (d + 1)
    ForeignCall _ f args
      | enabled fe "bytes",
        Just base <- toBaseKind f,
        kb :<| Empty <- argSources fe d args -> do
          slow <- callOutExit True fe d instr sect
          b <- loadB kb
          listHelper d slow ("@unison_jit_bytes_to_base(ptr %ctx, ptr " <> b <> ", i64 " <> tshow base <> ")")
          k (d + 1)
    ForeignCall _ f args
      | enabled fe "bytes",
        Just base <- fromBaseKind f,
        kb :<| Empty <- argSources fe d args,
        True -> do
          let PackedTag rightTag = TT.rightTag
          slow <- callOutExit True fe d instr sect
          b <- loadB kb
          listHelper d slow ("@unison_jit_bytes_from_base(ptr %ctx, ptr " <> b <> ", i64 " <> tshow base <> ", i64 " <> tshow rightTag <> ")")
          k (d + 1)
    Prim2 IDXS i j
      | enabled fe "list",
        Just noneIx <- Map.lookup (KeyEnum TT.noneTag) (envPool (feEnv fe)) -> do
          let PackedTag someTag = TT.someTag
          slow <- callOutExit True fe d instr sect
          ix <- loadU (d - i)
          l <- loadB (d - j)
          none <- poolValue noneIx
          listHelper d slow ("@unison_jit_list_index(ptr %ctx, ptr " <> l <> ", i64 " <> ix <> ", ptr " <> none <> ", i64 " <> tshow someTag <> ")")
          k (d + 1)
    Prim2 REFW i j
      | enabled fe "ref",
        Just unitIx <- Map.lookup (KeyEnum TT.unitTag) (envPool (feEnv fe)) -> do
          genRefWrite fe d (d - i) (d - j) unitIx instr sect
          k (d + 1)
    Prim2 op i j
      | enabled fe "cmp",
        op `elem` [EQLU, LEQU, LESU, CMPU] -> do
          genUniversal fe d op (d - i) (d - j) instr sect
          k (d + 1)
    ForeignCall _ MutableArray_size args
      | enabled fe "array",
        ka :<| Empty <- argSources fe d args -> do
          genArrayOp fe d (mutableArrayWrap fe) ka Nothing Nothing instr sect
          k (d + 1)
    ForeignCall _ MutableArray_read args
      | enabled fe "array",
        ka :<| ki :<| Empty <- argSources fe d args -> do
          genArrayOp fe d (mutableArrayWrap fe) ka (Just ki) Nothing instr sect
          k (d + 1)
    ForeignCall _ MutableArray_write args
      | enabled fe "array",
        ka :<| ki :<| kv :<| Empty <- argSources fe d args,
        Just unitIx <- Map.lookup (KeyEnum TT.unitTag) (envPool (feEnv fe)) -> do
          genArrayOp fe d (mutableArrayWrap fe) ka (Just ki) (Just (Pair kv unitIx)) instr sect
          k (d + 1)
    ForeignCall _ ImmutableArray_size args
      | enabled fe "array",
        ka :<| Empty <- argSources fe d args -> do
          genArrayOp fe d (lArrayWrap (envLayouts (feEnv fe))) ka Nothing Nothing instr sect
          k (d + 1)
    ForeignCall _ ImmutableArray_read args
      | enabled fe "array",
        ka :<| ki :<| Empty <- argSources fe d args -> do
          genArrayOp fe d (lArrayWrap (envLayouts (feEnv fe))) ka (Just ki) Nothing instr sect
          k (d + 1)
    -- the rest of the array builtins: C helpers (see "Arrays and Refs" in jit_rt.c)
    ForeignCall _ f args
      | enabled fe "array",
        Just op <- arrayForeign f -> do
          genArrayForeign fe d op (argSources fe d args) instr sect
          k (d + 1)
    ForeignCall _ f args
      | enabled fe "ptr",
        Just op <- ptrForeign f -> do
          genPtrOp fe d op (argSources fe d args) instr sect
          k (d + 1)
    -- Universal.murmurHashUntyped is Value.value (VALU) followed by the
    -- foreign hash of the reflected value. The two together are one C helper
    -- that hashes the closures directly ("Universal.murmurHashUntyped" in
    -- jit_rt.c); the reflected value's slot gets the original value, which
    -- nothing reads. A value the helper doesn't handle goes to the call-out
    -- for VALU, after which the foreign call is a call-out of its own.
    Prim1 VALU i
      | enabled fe "hash",
        Ins _ (Ins (ForeignCall _ Universal_murmurHashUntyped (VArg1 0)) rest) <- sect -> do
          slow <- callOutExit True fe d instr sect
          u <- loadU (d - i)
          b <- loadB (d - i)
          r <- fresh "pair"
          emit (r <> " = call { i64, i64 } @unison_jit_murmur(i64 " <> u <> ", ptr " <> b <> ")")
          ok <- fresh "ok"
          emit (ok <> " = extractvalue { i64, i64 } " <> r <> ", 0")
          miss <- fresh "miss"
          emit (miss <> " = icmp eq i64 " <> ok <> ", 0")
          branchIf "hash" miss slow
          h <- fresh "hash"
          emit (h <> " = extractvalue { i64, i64 } " <> r <> ", 1")
          storeU (d + 1) u
          storeB (d + 1) b
          result fe (d + 1) (feTagNat fe) h
          genSection fe (d + 2) rest
    -- Refs: Scope.ref, Ref.readForCas, Ticket.read and Ref.cas
    Prim1 REFN i | enabled fe "ref" -> do
      slow <- callOutExit True fe d instr sect
      u <- loadU (d - i)
      b <- loadB (d - i)
      requireTagged slow (D.singleton b)
      listHelper d slow ("@unison_jit_ref_new(ptr %ctx, i64 " <> u <> ", ptr " <> b <> ")")
      k (d + 1)
    Prim1 RRFC i
      | enabled fe "ref",
        not (envSandboxed (feEnv fe)) -> do
          slow <- callOutExit True fe d instr sect
          r <- loadB (d - i)
          listHelper d slow ("@unison_jit_ref_read_for_cas(ptr %ctx, ptr " <> r <> ")")
          k (d + 1)
    Prim1 TIKR i | enabled fe "ref" -> do
      let ls = envLayouts (feEnv fe)
      slow <- callOutExit True fe d instr sect
      p <- loadB (d - i)
      raw <- fresh "raw"
      emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
      fo <- taggedObject "foreign" raw (lForeignInfo ls) slow
      wrapped <- loadAt fo "wrap" "i64" (lHeaderBytes ls)
      w <- taggedObjectTag "ticket" wrapped (lTicketWrap ls) slow
      valp <- loadAt w "val" "i64" (lHeaderBytes ls)
      Pair u b <- valFields fe valp slow
      storeU (d + 1) u
      storeB (d + 1) b
      k (d + 1)
    RefCAS i j kv
      | enabled fe "ref",
        not (envSandboxed (feEnv fe)) -> do
          slow <- callOutExit True fe d instr sect
          r <- loadB (d - i)
          t <- loadB (d - j)
          u <- loadU (d - kv)
          b <- loadB (d - kv)
          requireTagged slow (D.singleton b)
          -- the non-moving barrier for the content a successful swap
          -- overwrites: pushed before the attempt (a push for a swap that
          -- then fails is harmless), so that the helper tests nothing;
          -- the MutVar# is reached through the Ref's wrappers as a read does
          when (rNonmoving (envRts (feEnv fe)) && enabled fe "nmbarrier") $ do
            Triple mv _ _ <- refFields fe (d - i) slow
            mvp <- fresh "mutvar.p"
            emit (mvp <> " = inttoptr i64 " <> mv <> " to ptr")
            varA <- fresh "var.a"
            emit (varA <> " = getelementptr i64, ptr " <> mvp <> ", i64 " <> tshow (rMutVarVar (envRts (feEnv fe))))
            pushOld fe [varA]
          res <- fresh "cas"
          emit (res <> " = call i64 @unison_jit_ref_cas(ptr %ctx, ptr " <> r <> ", ptr " <> t <> ", i64 " <> u <> ", ptr " <> b <> ")")
          miss <- fresh "miss"
          emit (miss <> " = icmp slt i64 " <> res <> ", 0")
          branchIf "cas" miss slow
          c <- fresh "c"
          emit (c <> " = icmp eq i64 " <> res <> ", 1")
          resultBool fe d c
          k (d + 1)
    Prim2 op i j | prim2Supported op -> do
      x <- loadU (d - i)
      y <- loadU (d - j)
      genPrim2 fe d op x y sect
      k (d + 1)
    _ -> genCallOut fe d instr sect

-- | The boolean in slot @k@ as an i1. One still held as an i1 costs
-- nothing; otherwise the closure must be an enumeration (else @slow@),
-- and it is true unless its tag is the false constructor's, which is how
-- the interpreter reads one.
loadBoolean :: FnEnv -> Int -> Text -> Gen Text
loadBoolean fe k slow =
  slotKind k >>= \case
    Just c -> pure c
    Nothing -> do
      let layout = lData (envLayouts (feEnv fe)) V.! 0
          PackedTag false = TT.falseTag
      p <- loadB k
      raw <- fresh "raw"
      emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
      tagBits <- fresh "ptrtag"
      emit (tagBits <> " = and i64 " <> raw <> ", 7")
      notEnum <- fresh "notenum"
      emit (notEnum <> " = icmp ne i64 " <> tagBits <> ", " <> tshow (lPtrTag layout))
      branchIf "enum" notEnum slow
      base <- fresh "base"
      emit (base <> " = and i64 " <> raw <> ", -8")
      packed <- loadAt base "tag" "i64" (lFieldOffset layout (lPtrs layout))
      c <- fresh "bool"
      emit (c <> " = icmp ne i64 " <> packed <> ", " <> tshow false)
      pure c

-- | An instruction the generator has no code for: the interpreter runs
-- it, and native code continues after it in an auxiliary function (a
-- re-entry point). Not worth it when the instruction's results are
-- yielded straight away, or when the instruction reshapes the stack; the
-- interpreter then takes the whole section.
genCallOut :: FnEnv -> Int -> GInstr (RComb Val) -> MSection -> Gen ()
genCallOut fe d instr sect = do
  l <- callOutExit False fe d instr sect
  emit ("br label %" <> l)

-- | The exit block for leaving an instruction to the interpreter: a
-- call-out when one is possible, else a resume at the section. Also the
-- slow path of instructions with a native fast path (@slowPath@): the
-- code after a slow path is only needed when the fast path misses, so its
-- re-entry function can be left for later.
callOutExit :: Bool -> FnEnv -> Int -> GInstr (RComb Val) -> MSection -> Gen Text
callOutExit slowPath fe d instr sect = case (pushCount instr, sect) of
  (Just n, Ins _ rest)
    | enabled fe "callout",
      callOutWorthwhile instr rest ->
        genAuxFunction slowPath fe (d + n) (currentBase fe) rest >>= \case
          Nothing -> resume
          Just (Pair _ cell) -> exitBlock fe d (CallOut (feCix fe) instr rest n cell)
  _ -> resume
  where
    resume = exitBlock fe d (Resume (feCix fe) sect)

-- | How many values an instruction leaves on the stack, or Nothing for
-- one that changes the stack in other ways (captures and discards cut it
-- back to a mark). MCode doesn't record this, so the trampoline checks
-- the stack pointer against it before re-entering native code; a wrong
-- entry here costs a resume, not correctness. Every constructor is
-- listed so that a new instruction fails to compile until it is added.
-- | The slots a @Pack@'s arguments come from, in field order, when the
-- code generator can build the constructor (one or two fields so far).
packFields :: FnEnv -> Int -> Args -> Maybe (Deque Int)
packFields fe d args = case args of
  ZArgs -> Nothing
  _ -> Just (argSources fe d args)

-- | Branches to @slow@ if any of the boxed values is an untagged pointer.
-- The interpreter can leave one in a stack slot: a top-level constant such
-- as @noneClo@ stored as itself puts the static closure's address there,
-- which is untagged whether or not the CAF has been forced (the bang in
-- @bpoke@ evaluates it but stores the same pointer). Native code must not copy
-- such a pointer into a strict field (a @Val@'s, a constructor's), because
-- GHC's optimized code reads a strict field without evaluating it and
-- would take the thunk's words for the constructor's fields. Reads through
-- a pointer are guarded by the tag switch in 'genDMatchClosure'; this
-- guards the writes. (Found 2026-10-03: a @None@ from a call-out packed into
-- a pair crashed the GC in eager mode on the optimized build.)
requireTagged :: Text -> Deque Text -> Gen ()
requireTagged slow bs = do
  zs <- forM bs $ \b -> do
    raw <- fresh "raw"
    emit (raw <> " = ptrtoint ptr " <> b <> " to i64")
    t <- fresh "ptrtag"
    emit (t <> " = and i64 " <> raw <> ", 7")
    z <- fresh "untagged"
    emit (z <> " = icmp eq i64 " <> t <> ", 0")
    pure z
  case zs of
    Empty -> pure ()
    z0 :<| rest -> do
      anyZ <- foldM (\acc z -> do r <- fresh "untagged"; emit (r <> " = or i1 " <> acc <> ", " <> z); pure r) z0 rest
      branchIf "tagged" anyZ slow

-- | Allocates a constructor with the given fields and pushes it. Each
-- Pack allocates separately, since a run of instructions can exit between
-- two Packs and words taken for a later one would be left uninitialized
-- in the nursery, which the debug RTS's heap walker rejects. An untagged
-- field value goes to @slow@.
genPack :: FnEnv -> Int -> PackedTag -> Deque Int -> Text -> Gen ()
genPack fe d (PackedTag t) fields slow = do
  -- the fields, before the allocation call so nothing is held across it
  vals <- loadSources fields
  requireTagged slow (fmap (\(Pair _ b) -> b) vals)
  genPackObj fe (d + 1) (tshow t) vals

-- | Allocates a data constructor with the given packed tag (a register or
-- a constant) and field values, and stores it in slot @dst@.
genPackObj :: FnEnv -> Int -> Text -> Deque (Pair Text Text) -> Gen ()
genPackObj fe dst tag vals = do
  tp <- genPackPtr fe tag vals
  storeU dst "-1"
  storeB dst tp

-- | Allocates a data constructor with the given packed tag (a register or
-- a constant) and field values, and gives its tagged pointer. The tag is
-- the first word after the field pointers (the layout the probes found,
-- "Layouts" in design.md).
genPackPtr :: FnEnv -> Text -> Deque (Pair Text Text) -> Gen Text
genPackPtr fe tag vals = do
  let env = feEnv fe
      ls = envLayouts env
      rts = envRts env
      n = D.size vals
      wide = n > 6
      layout = if wide then lDataG ls else lData ls V.! n
      ptrTag = lPtrTag layout
      conWords = 1 + lPtrs layout + lNptrs layout
      -- a DataG also gets its two arrays, in the same chunk
      cardWords = (n + (1 `shiftL` rCardBits rts) - 1) `shiftR` rCardBits rts
      cardWords' = (cardWords + 7) `div` 8
      bytesWords = rBytesHeader rts + n
      ptrsWords = rPtrsHeader rts + n + cardWords'
      words
        | wide = conWords + bytesWords + ptrsWords
        | otherwise = conWords
  -- charge the budget and allocate
  obj <- allocWords env words
  let word i = do
        a <- fresh "w"
        emit (a <> " = getelementptr i64, ptr " <> obj <> ", i64 " <> tshow i)
        pure a
      payload i = word (1 + i) -- after the header
      storeAt i what = do
        a <- word i
        emit ("store " <> what <> ", ptr " <> a)
  hdr <- word 0
  emit ("store i64 " <> tshow (lInfo layout) <> ", ptr " <> hdr)
  tagA <- payload (lPtrs layout)
  emit ("store i64 " <> tag <> ", ptr " <> tagA)
  if not wide
    then iforM_ vals $ \j (Pair u b) -> do
      ba <- payload j
      emit ("store ptr " <> b <> ", ptr " <> ba)
      ua <- payload (lPtrs layout + 1 + j)
      emit ("store i64 " <> u <> ", ptr " <> ua)
    else do
      -- the chunk after the constructor: the ByteArray#, then the Array#.
      -- The arrays hold the fields in reverse: element n-1-j is field j.
      let ubytes = conWords
          bptrs = ubytes + bytesWords
      storeAt ubytes ("i64 " <> tshow (rArrWordsInfo rts))
      storeAt (ubytes + rBytesCount rts) ("i64 " <> tshow (8 * n))
      -- the Array#: element count, then payload size including the card table
      storeAt bptrs ("i64 " <> tshow (rArrPtrsInfo rts))
      storeAt (bptrs + rPtrsCount rts) ("i64 " <> tshow n)
      storeAt (bptrs + rPtrsSize rts) ("i64 " <> tshow (n + cardWords'))
      forM_ [0 .. cardWords' - 1] $ \c -> storeAt (bptrs + rPtrsHeader rts + n + c) "i64 0"
      iforM_ vals $ \j (Pair u b) -> do
        storeAt (ubytes + rBytesHeader rts + (n - 1 - j)) ("i64 " <> u)
        storeAt (bptrs + rPtrsHeader rts + (n - 1 - j)) ("ptr " <> b)
      -- the constructor's two array fields
      ua <- word ubytes
      storeAt 1 ("ptr " <> ua)
      ba <- word bptrs
      storeAt 2 ("ptr " <> ba)
  -- the result is the tagged pointer
  oi <- fresh "obj"
  emit (oi <> " = ptrtoint ptr " <> obj <> " to i64")
  ti <- fresh "tagged"
  emit (ti <> " = or i64 " <> oi <> ", " <> tshow (ptrTag :: Int))
  tp <- fresh "tagged"
  emit (tp <> " = inttoptr i64 " <> ti <> " to ptr")
  pure tp

-- | The text of a module's boxing helper, @unison_box_witness@, which a
-- 'Box' of a witness calls (Unison.Runtime.Wide): given the packed tag,
-- the field count and the field values of an unboxed constructor, it
-- allocates the object and gives its tagged pointer, the same allocation
-- a Pack makes, or null when a field is an untagged pointer, which sends
-- the instruction to the interpreter. One function per module
-- rather than code at every site: a function with many small constructors
-- escaping had three copies of all this at each of them, and its re-entry
-- functions copies of those, 127 MB of IR for one module (2026-10-28).
boxHelperText :: Env -> Text
boxHelperText env
  | not wideOn = ""
  | otherwise =
      let fe = FnEnv env "box" (CIx Ty.unitRef 0 0) 0 0 nullPtr Nothing 0 "%tag.char" "%tag.float" "%tag.int" "%tag.nat" D.empty False False Nothing Nothing boxHelperName True Nothing
          gs0 = initialState 0 (envCells env) (envKnown env) False
          gs = flip execState gs0 $ do
            failL <- freshLabel "fail"
            arms <- forM [0 .. wideK] $ \n -> Pair n <$> freshLabel ("fields" <> tshow n)
            -- the switch is the entry block's one instruction, and the
            -- entry block is closed before the arms so that it comes
            -- first in the text: the arms are branched to, and an entry
            -- block with predecessors is refused
            emit ("switch i64 %n, label %" <> failL <> " [ " <> intercalateT " " (D.fromList ["i64 " <> tshow n <> ", label %" <> l | Pair n l <- arms]) <> " ]")
            startBlock "unreachable"
            forM_ arms $ \(Pair n l) ->
              sideBlockNamed l $ do
                let vals = D.fromList (take n [Pair "%u0" "%b0", Pair "%u1" "%b1"])
                requireTagged failL (fmap (\(Pair _ b) -> b) vals)
                tp <- genPackPtr fe "%tagw" vals
                emit ("ret ptr " <> tp)
            sideBlockNamed failL (emit "ret ptr null")
            startBlock "unreachable"
          block (Pair l is)
            | l == "unreachable" = D.empty
            | otherwise = (l <> ":") <| fmap ("  " <>) is
          -- one pair per field the convention can carry: the call passes that many
          header = "define internal ptr @" <> boxHelperName <> "(ptr %ctx, ptr %pool, i64 %tagw, i64 %n" <> foldMap (\k -> ", i64 %u" <> tshow k <> ", ptr %b" <> tshow k) [0 .. wideK - 1] <> ") {"
       in unlinesT (gsDescText gs <> (header <| foldMap block (gsBlocks gs)) |> "}")

boxHelperName :: Text
boxHelperName = "unison_box_witness"

-- | Allocates a record with the given fields (in ascending field-name
-- order, the shape's slot order) and pushes it: the record closure, its
-- values' @Array#@ and a @Val@ box per field, in one chunk. The shape's
-- words (the names' array, the field numbers' and the slots' arrays, the
-- shape reference, the names' offset and length) are copied from the pool's
-- empty record of the shape at @protoIx@. An untagged field value goes to @slow@.
genRecPack :: FnEnv -> Int -> Int -> Deque Int -> Text -> Gen ()
genRecPack fe d protoIx fields slow = do
  let env = feEnv fe
      ls = envLayouts env
      rts = envRts env
      layout = lRecord ls
      vl = lVal ls
      n = D.size fields
      recWords = 1 + lPtrs layout + lNptrs layout
      cardWords = (n + (1 `shiftL` rCardBits rts) - 1) `shiftR` rCardBits rts
      cardWords' = (cardWords + 7) `div` 8
      arrWords = rPtrsHeader rts + n + cardWords'
      valWords = 1 + lPtrs vl + lNptrs vl
      words = recWords + arrWords + n * valWords
      -- the chunk: the record, then the Array#, then the Vals
      arr = recWords
      valsAt = arr + arrWords
  -- the fields, before the allocation call so nothing is held across it
  vals <- loadSources fields
  requireTagged slow (fmap (\(Pair _ b) -> b) vals)
  -- the shape, from the prototype
  proto <- poolValue protoIx
  pi' <- fresh "proto"
  emit (pi' <> " = ptrtoint ptr " <> proto <> " to i64")
  pb <- fresh "proto.base"
  emit (pb <> " = and i64 " <> pi' <> ", -8")
  names <- loadAt pb "names" "ptr" (lFieldOffset layout 0)
  keys <- loadAt pb "keys" "ptr" (lFieldOffset layout 1)
  slots <- loadAt pb "slots" "ptr" (lFieldOffset layout 2)
  ref <- loadAt pb "shaperef" "i64" (lFieldOffset layout (lPtrs layout))
  noff <- loadAt pb "noff" "i64" (lFieldOffset layout (lPtrs layout + 1))
  nlen <- loadAt pb "nlen" "i64" (lFieldOffset layout (lPtrs layout + 2))
  -- charge the budget and allocate
  obj <- allocWords env words
  let word i = do
        a <- fresh "w"
        emit (a <> " = getelementptr i64, ptr " <> obj <> ", i64 " <> tshow i)
        pure a
      storeAt i what = do
        a <- word i
        emit ("store " <> what <> ", ptr " <> a)
      tagged i tg = do
        a <- word i
        v <- fresh "addr"
        emit (v <> " = ptrtoint ptr " <> a <> " to i64")
        tv <- fresh "tagged"
        emit (tv <> " = or i64 " <> v <> ", " <> tshow (tg :: Int))
        tp <- fresh "tagged"
        emit (tp <> " = inttoptr i64 " <> tv <> " to ptr")
        pure tp
  -- the Array#: element count, then payload size including the card table
  storeAt arr ("i64 " <> tshow (rArrPtrsInfo rts))
  storeAt (arr + rPtrsCount rts) ("i64 " <> tshow n)
  storeAt (arr + rPtrsSize rts) ("i64 " <> tshow (n + cardWords'))
  forM_ [0 .. cardWords' - 1] $ \c -> storeAt (arr + rPtrsHeader rts + n + c) "i64 0"
  -- the Vals: pointer b, then word u; element j of the array is Val j (tag 1)
  iforM_ vals $ \j (Pair u b) -> do
    let vb = valsAt + j * valWords
    storeAt vb ("i64 " <> tshow (lInfo vl))
    storeAt (vb + 1) ("ptr " <> b)
    storeAt (vb + 1 + lPtrs vl) ("i64 " <> u)
    vp <- tagged vb 1
    storeAt (arr + rPtrsHeader rts + j) ("ptr " <> vp)
  -- the record: the shape's words, then the values' array, offset and length
  storeAt 0 ("i64 " <> tshow (lInfo layout))
  storeAt 1 ("ptr " <> names)
  storeAt 2 ("ptr " <> keys)
  storeAt 3 ("ptr " <> slots)
  ap <- word arr
  storeAt 4 ("ptr " <> ap)
  storeAt (1 + lPtrs layout) ("i64 " <> ref)
  storeAt (2 + lPtrs layout) ("i64 " <> noff)
  storeAt (3 + lPtrs layout) ("i64 " <> nlen)
  storeAt (4 + lPtrs layout) "i64 0"
  storeAt (5 + lPtrs layout) ("i64 " <> tshow n)
  tp <- tagged 0 (lPtrTag layout)
  storeU (d + 1) "-1"
  storeB (d + 1) tp

-- | Pushes the named fields of the record in slot @d - i@ onto slots
-- d+1..d+n, first field on top (as the interpreter's @dumpSeg@ does). The
-- slot of each field comes from the value's own shape, through
-- @unison_jit_rec_pos@, since the same code runs for records of every
-- shape the pattern matches. Anything that isn't a record, a field the
-- record doesn't have, or an element that isn't an evaluated @Val@
-- branches to @slow@.
genRecUnpack :: FnEnv -> Int -> Int -> [FieldRef] -> Text -> Gen ()
genRecUnpack fe d i fields slow = do
  let ls = envLayouts (feEnv fe)
      rts = envRts (feEnv fe)
      layout = lRecord ls
      vl = lVal ls
      n = length fields
  p <- loadB (d - i)
  raw <- fresh "raw"
  emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
  tagBits <- fresh "ptrtag"
  emit (tagBits <> " = and i64 " <> raw <> ", 7")
  notTag <- fresh "notrec"
  emit (notTag <> " = icmp ne i64 " <> tagBits <> ", " <> tshow (lPtrTag layout))
  branchIf "record" notTag slow
  base <- fresh "base"
  emit (base <> " = and i64 " <> raw <> ", -8")
  info <- loadAt base "info" "i64" 0
  notRec <- fresh "notrec"
  emit (notRec <> " = icmp ne i64 " <> info <> ", " <> tshow (lInfo layout))
  branchIf "record" notRec slow
  arr <- loadAt base "vals" "ptr" (lFieldOffset layout 3)
  voff <- loadAt base "voff" "i64" (lFieldOffset layout (lPtrs layout + 3))
  forM_ (zip [0 ..] fields) $ \(j, FieldRef f) -> do
    pos <- fresh "pos"
    emit (pos <> " = call i64 @unison_jit_rec_pos(ptr " <> p <> ", i64 " <> tshow f <> ")")
    missing <- fresh "nofield"
    emit (missing <> " = icmp slt i64 " <> pos <> ", 0")
    branchIf "field" missing slow
    ix <- fresh "ix"
    emit (ix <> " = add i64 " <> voff <> ", " <> pos)
    ix' <- fresh "ix"
    emit (ix' <> " = add i64 " <> ix <> ", " <> tshow (rPtrsHeader rts))
    ea <- fresh "elem.a"
    emit (ea <> " = getelementptr i64, ptr " <> arr <> ", i64 " <> ix')
    v <- fresh "elem"
    emit (v <> " = load ptr, ptr " <> ea)
    vi <- fresh "elem"
    emit (vi <> " = ptrtoint ptr " <> v <> " to i64")
    vt <- fresh "elem.tag"
    emit (vt <> " = and i64 " <> vi <> ", 7")
    notVal <- fresh "notval"
    emit (notVal <> " = icmp ne i64 " <> vt <> ", " <> tshow (lPtrTag vl))
    branchIf "val" notVal slow
    vb <- fresh "elem.base"
    emit (vb <> " = and i64 " <> vi <> ", -8")
    b <- loadAt vb "fb" "ptr" (lFieldOffset vl 0)
    u <- loadAt vb "fu" "i64" (lFieldOffset vl (lPtrs vl))
    storeU (d + n - j) u
    storeB (d + n - j) b

-- | Loads through a Ref: the closure in slot @k@ must be @Foreign
-- (WrapIORef ref)@, checked by info pointer, and the MutVar#'s content an
-- evaluated @Val@ (pointer tag 1). Anything else branches to @slow@.
-- Gives the MutVar# address and the Val's fields.
refFields :: FnEnv -> Int -> Text -> Gen (Triple Text Text Text)
refFields fe k slow = do
  let ls = envLayouts (feEnv fe)
      rts = envRts (feEnv fe)
      check what c = do
        l <- freshLabel what
        emit ("br i1 " <> c <> ", label %" <> slow <> ", label %" <> l <> unlikely)
        startBlock l
      loadFrom from what ty off = do
        a <- fresh (what <> ".a")
        emit (a <> " = add i64 " <> from <> ", " <> tshow off)
        pp <- fresh (what <> ".p")
        emit (pp <> " = inttoptr i64 " <> a <> " to ptr")
        v <- fresh what
        emit (v <> " = load " <> ty <> ", ptr " <> pp)
        pure v
      -- an object with pointer tag 7 and the given info pointer; gives its untagged address
      object what raw info = do
        tagBits <- fresh "ptrtag"
        emit (tagBits <> " = and i64 " <> raw <> ", 7")
        notTag <- fresh "nottag"
        emit (notTag <> " = icmp ne i64 " <> tagBits <> ", 7")
        check what notTag
        base <- fresh what
        emit (base <> " = and i64 " <> raw <> ", -8")
        i <- loadFrom base (what <> ".info") "i64" (0 :: Int)
        notInfo <- fresh "notinfo"
        emit (notInfo <> " = icmp ne i64 " <> i <> ", " <> tshow info)
        check what notInfo
        pure base
  p <- loadB k
  raw <- fresh "raw"
  emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
  fo <- object "foreign" raw (lForeignInfo ls)
  wrapped <- loadFrom fo "wrap" "i64" (lHeaderBytes ls)
  w <- object "ioref" wrapped (lIORefInfo ls)
  mv <- loadFrom w "mutvar" "i64" (lHeaderBytes ls)
  valp <- loadFrom mv "val" "i64" (8 * rMutVarVar rts)
  vtag <- fresh "ptrtag"
  emit (vtag <> " = and i64 " <> valp <> ", 7")
  notVal <- fresh "notval"
  emit (notVal <> " = icmp ne i64 " <> vtag <> ", " <> tshow (lPtrTag (lVal ls)))
  check "val" notVal
  vbase <- fresh "val"
  emit (vbase <> " = and i64 " <> valp <> ", -8")
  b <- loadFrom vbase "vb" "ptr" (lFieldOffset (lVal ls) 0)
  u <- loadFrom vbase "vu" "i64" (lFieldOffset (lVal ls) 1)
  pure (Triple mv u b)

-- | @Ref.read@: the Val's fields go to the result slot.
genRefRead :: FnEnv -> Int -> Int -> GInstr (RComb Val) -> MSection -> Gen ()
genRefRead fe d k instr sect = do
  slow <- callOutExit True fe d instr sect
  Triple _ u b <- refFields fe k slow
  storeU (d + 1) u
  storeB (d + 1) b

-- | @Ref.write@: a fresh @Val@ holding the value, stored through the
-- runtime's barrier; the result is unit.
genRefWrite :: FnEnv -> Int -> Int -> Int -> Int -> GInstr (RComb Val) -> MSection -> Gen ()
genRefWrite fe d k kv unitIx instr sect = do
  let env = feEnv fe
      ls = envLayouts env
      layout = lVal ls
      words = 1 + lPtrs layout + lNptrs layout
  slow <- callOutExit True fe d instr sect
  -- the value, before anything else: the allocation call is a GC-safe
  -- point only for what is on the Unison stack, not for registers
  u <- loadU kv
  b <- loadB kv
  requireTagged slow (D.singleton b)
  Triple mv _ _ <- refFields fe k slow
  obj <- allocWords env words
  hdr <- fresh "w"
  emit (hdr <> " = getelementptr i64, ptr " <> obj <> ", i64 0")
  emit ("store i64 " <> tshow (lInfo layout) <> ", ptr " <> hdr)
  ba <- fresh "w"
  emit (ba <> " = getelementptr i64, ptr " <> obj <> ", i64 1")
  emit ("store ptr " <> b <> ", ptr " <> ba)
  ua <- fresh "w"
  emit (ua <> " = getelementptr i64, ptr " <> obj <> ", i64 2")
  emit ("store i64 " <> u <> ", ptr " <> ua)
  oi <- fresh "obj"
  emit (oi <> " = ptrtoint ptr " <> obj <> " to i64")
  ti <- fresh "tagged"
  emit (ti <> " = or i64 " <> oi <> ", " <> tshow (lPtrTag layout))
  tp <- fresh "tagged"
  emit (tp <> " = inttoptr i64 " <> ti <> " to ptr")
  mvp <- fresh "mutvar.p"
  emit (mvp <> " = inttoptr i64 " <> mv <> " to ptr")
  -- the non-moving barrier for the content the write overwrites, here
  -- rather than in the helper, so that the helper tests nothing at runtime
  -- (under the default collector this is not generated)
  varA <- fresh "var.a"
  emit (varA <> " = getelementptr i64, ptr " <> mvp <> ", i64 " <> tshow (rMutVarVar (envRts env)))
  pushOld fe [varA]
  emit ("call void @unison_jit_write_mutvar(ptr %ctx, ptr " <> mvp <> ", ptr " <> tp <> ")")
  poolConstant fe d unitIx

-- | Universal comparison (@==@, @<=@, @<@, @compare@ on any type). The
-- fast path: both values unboxed with the same type-tag closure, which is
-- how @Val@'s instances compare them (a word comparison, signed for Int,
-- unsigned for Nat, bitwise for Float and Char). Anything else goes to the
-- IR helpers @unison_jit_ueq@ / @unison_jit_ucmp@, which walk both values
-- and answer "not handled" for the cases they leave to the call-out
-- ("Hashing and comparison" in design.md).
genUniversal :: FnEnv -> Int -> Prim2 -> Int -> Int -> GInstr (RComb Val) -> MSection -> Gen ()
genUniversal fe d op ki kj instr sect = do
  slow <- callOutExit True fe d instr sect
  bi <- loadB ki
  bj <- loadB kj
  ui <- loadU ki
  uj <- loadU kj
  same <- fresh "same"
  emit (same <> " = icmp eq ptr " <> bi <> ", " <> bj)
  let isTag name = do
        c <- fresh "istag"
        emit (c <> " = icmp eq ptr " <> bi <> ", " <> name)
        pure c
  isNat <- isTag (feTagNat fe)
  isInt <- isTag (feTagInt fe)
  isOther <- case op of
    EQLU -> do
      c1 <- isTag (feTagChar fe)
      c2 <- isTag (feTagFloat fe)
      o <- fresh "istag"
      emit (o <> " = or i1 " <> c1 <> ", " <> c2)
      pure o
    _ -> pure "false"
  num <- fresh "isnum"
  emit (num <> " = or i1 " <> isNat <> ", " <> isInt)
  known <- fresh "known"
  emit (known <> " = or i1 " <> num <> ", " <> isOther)
  fast <- fresh "fast"
  emit (fast <> " = and i1 " <> same <> ", " <> known)
  go <- freshLabel "univ"
  -- which kinds of rope the helper is to take: texts, bytes
  let kinds = (if enabled fe "text" then 1 else 0) + (if enabled fe "bytes" then 2 else 0) :: Int
      isCmp = op == CMPU
      deliver c = if isCmp then result fe d (feTagInt fe) c else resultBool fe d c
  -- anything but two numbers of the same type goes to the IR helper, which
  -- walks the two values ("Universal.== and Universal.compare" in
  -- jit_helpers.c) and answers "not handled" for what it leaves to the
  -- interpreter: functions of different references, maps, mismatched kinds
  feq <- freshLabel "feq"
  emit ("br i1 " <> fast <> ", label %" <> go <> ", label %" <> feq <> likely)
  startBlock feq
  r <- fresh "pair"
  let helper = if op == EQLU then "unison_jit_ueq" else "unison_jit_ucmp"
  emit (r <> " = call { i64, i64 } @" <> helper <> "(i64 " <> ui <> ", ptr " <> bi <> ", i64 " <> uj <> ", ptr " <> bj <> ", i64 " <> tshow kinds <> ")")
  okv <- fresh "ok"
  emit (okv <> " = extractvalue { i64, i64 } " <> r <> ", 0")
  miss <- fresh "miss"
  emit (miss <> " = icmp eq i64 " <> okv <> ", 0")
  ok <- freshLabel "feq.ok"
  emit ("br i1 " <> miss <> ", label %" <> slow <> ", label %" <> ok <> unlikely)
  startBlock ok
  v <- fresh "v"
  emit (v <> " = extractvalue { i64, i64 } " <> r <> ", 1")
  c2 <- case op of
    EQLU -> cmp "ne" v "0"
    LEQU -> cmp "sle" v "0"
    LESU -> cmp "slt" v "0"
    _ -> pure v
  join <- freshLabel "univ.join"
  emit ("br label %" <> join)
  startBlock go
  c1 <- genUniversalValue op isInt ui uj
  emit ("br label %" <> join)
  startBlock join
  c <- fresh "c"
  emit (c <> " = phi " <> (if isCmp then "i64" else "i1") <> " [ " <> c1 <> ", %" <> go <> " ], [ " <> c2 <> ", %" <> ok <> " ]")
  deliver c

-- | The comparison of two words of the same numeric type: an i1 for the
-- boolean operations, the Int -1, 0 or 1 for compare.
genUniversalValue :: Prim2 -> Text -> Text -> Text -> Gen Text
genUniversalValue op isInt ui uj = do
  let signedUnsigned s u = do
        cs <- cmp s ui uj
        cu <- cmp u ui uj
        r <- fresh "c"
        emit (r <> " = select i1 " <> isInt <> ", i1 " <> cs <> ", i1 " <> cu)
        pure r
  case op of
    EQLU -> cmp "eq" ui uj
    LEQU -> signedUnsigned "sle" "ule"
    LESU -> signedUnsigned "slt" "ult"
    _ -> do
      lt <- signedUnsigned "slt" "ult"
      eq <- cmp "eq" ui uj
      a <- fresh "r"
      emit (a <> " = select i1 " <> eq <> ", i64 0, i64 1")
      r <- fresh "r"
      emit (r <> " = select i1 " <> lt <> ", i64 -1, i64 " <> a)
      pure r

-- | An object with pointer tag 7 and the given info pointer, else branch
-- to @slow@; gives the untagged address.
taggedObject :: Text -> Text -> Int -> Text -> Gen Text
taggedObject what raw info slow = taggedObjectTag what raw (Pair info 7) slow

-- | The wrapper of a mutable array: its info pointer, and pointer tag 7.
mutableArrayWrap :: FnEnv -> Pair Int Int
mutableArrayWrap fe = Pair (lMutableArrayInfo (envLayouts (feEnv fe))) 7

-- | As 'taggedObject', for a constructor with the given (info, pointer tag).
taggedObjectTag :: Text -> Text -> Pair Int Int -> Text -> Gen Text
taggedObjectTag what raw (Pair info tag) slow = do
  tagBits <- fresh "ptrtag"
  emit (tagBits <> " = and i64 " <> raw <> ", 7")
  notTag <- fresh "nottag"
  emit (notTag <> " = icmp ne i64 " <> tagBits <> ", " <> tshow tag)
  branchIf what notTag slow
  base <- fresh what
  emit (base <> " = and i64 " <> raw <> ", -8")
  ip <- fresh (what <> ".info.p")
  emit (ip <> " = inttoptr i64 " <> base <> " to ptr")
  i <- fresh (what <> ".info")
  emit (i <> " = load i64, ptr " <> ip)
  notInfo <- fresh "notinfo"
  emit (notInfo <> " = icmp ne i64 " <> i <> ", " <> tshow info)
  branchIf what notInfo slow
  pure base

-- | Branches to @slow@ if the condition holds, else continues in a new block.
branchIf :: Text -> Text -> Text -> Gen ()
branchIf what c slow = do
  l <- freshLabel what
  emit ("br i1 " <> c <> ", label %" <> slow <> ", label %" <> l <> unlikely)
  startBlock l

-- | A load of the given type at a byte offset from an address held in an i64.
loadAt :: Text -> Text -> Text -> Int -> Gen Text
loadAt from what ty off = do
  a <- fresh (what <> ".a")
  emit (a <> " = add i64 " <> from <> ", " <> tshow off)
  pp <- fresh (what <> ".p")
  emit (pp <> " = inttoptr i64 " <> a <> " to ptr")
  v <- fresh what
  emit (v <> " = load " <> ty <> ", ptr " <> pp)
  pure v

-- | The fields of the evaluated @Val@ at the tagged address (else @slow@).
valFields :: FnEnv -> Text -> Text -> Gen (Pair Text Text)
valFields fe valp slow = do
  let ls = envLayouts (feEnv fe)
  vtag <- fresh "ptrtag"
  emit (vtag <> " = and i64 " <> valp <> ", 7")
  notVal <- fresh "notval"
  emit (notVal <> " = icmp ne i64 " <> vtag <> ", " <> tshow (lPtrTag (lVal ls)))
  branchIf "val" notVal slow
  vbase <- fresh "val"
  emit (vbase <> " = and i64 " <> valp <> ", -8")
  b <- loadAt vbase "vb" "ptr" (lFieldOffset (lVal ls) 0)
  u <- loadAt vbase "vu" "i64" (lFieldOffset (lVal ls) 1)
  pure (Pair u b)

-- | Allocates a @Val@ holding the value in slot @kv@; gives its tagged
-- address. The value is read before the allocation call; an untagged
-- boxed value goes to @slow@.
allocVal :: FnEnv -> Int -> Text -> Gen Text
allocVal fe kv slow = do
  let env = feEnv fe
      layout = lVal (envLayouts env)
      words = 1 + lPtrs layout + lNptrs layout
  u <- loadU kv
  b <- loadB kv
  requireTagged slow (D.singleton b)
  obj <- allocWords env words
  hdr <- fresh "w"
  emit (hdr <> " = getelementptr i64, ptr " <> obj <> ", i64 0")
  emit ("store i64 " <> tshow (lInfo layout) <> ", ptr " <> hdr)
  ba <- fresh "w"
  emit (ba <> " = getelementptr i64, ptr " <> obj <> ", i64 1")
  emit ("store ptr " <> b <> ", ptr " <> ba)
  ua <- fresh "w"
  emit (ua <> " = getelementptr i64, ptr " <> obj <> ", i64 2")
  emit ("store i64 " <> u <> ", ptr " <> ua)
  oi <- fresh "obj"
  emit (oi <> " = ptrtoint ptr " <> obj <> " to i64")
  ti <- fresh "tagged"
  emit (ti <> " = or i64 " <> oi <> ", " <> tshow (lPtrTag layout))
  tp <- fresh "tagged"
  emit (tp <> " = inttoptr i64 " <> ti <> " to ptr")
  pure tp

-- | @MutableArray.size@, @read@ and @write@ (the last two given an index
-- slot, write also a value slot and the pool index of unit). The closure
-- must be @Foreign (WrapMutableArray arr)@ and the index in bounds;
-- otherwise the call-out runs the foreign call, which raises the error.
-- A write does what compiled Haskell does: store, set the dirty info
-- pointer, mark the card.
genArrayOp :: FnEnv -> Int -> Pair Int Int -> Int -> Maybe Int -> Maybe (Pair Int Int) -> GInstr (RComb Val) -> MSection -> Gen ()
genArrayOp fe d wrap ka mki mwrite instr sect = do
  let ls = envLayouts (feEnv fe)
      rts = envRts (feEnv fe)
  slow <- callOutExit True fe d instr sect
  -- a value to write is boxed up front, before anything is loaded from the heap
  newVal <- traverse (\(Pair kv _) -> allocVal fe kv slow) mwrite
  p <- loadB ka
  raw <- fresh "raw"
  emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
  fo <- taggedObject "foreign" raw (lForeignInfo ls) slow
  wrapped <- loadAt fo "wrap" "i64" (lHeaderBytes ls)
  w <- taggedObjectTag "array" wrapped wrap slow
  arr <- loadAt w "arr" "i64" (lHeaderBytes ls)
  count <- loadAt arr "count" "i64" (8 * rPtrsCount rts)
  case mki of
    Nothing -> result fe d (feTagNat fe) count
    Just ki -> do
      ix <- loadU ki
      oob <- fresh "oob"
      emit (oob <> " = icmp uge i64 " <> ix <> ", " <> count)
      branchIf "inbounds" oob slow
      ea <- fresh "elem.a"
      emit (ea <> " = add i64 " <> ix <> ", " <> tshow (rPtrsHeader rts))
      arrP <- fresh "arr.p"
      emit (arrP <> " = inttoptr i64 " <> arr <> " to ptr")
      ep <- fresh "elem.p"
      emit (ep <> " = getelementptr i64, ptr " <> arrP <> ", i64 " <> ea)
      case (mwrite, newVal) of
        (Just (Pair _ unitIx), Just v) -> do
          pushOld fe [ep]
          emit ("store ptr " <> v <> ", ptr " <> ep)
          emit ("store i64 " <> tshow (rArrPtrsDirtyInfo rts) <> ", ptr " <> arrP)
          -- the card table follows the elements; one byte per 2^cardBits elements
          cardIx <- fresh "card"
          emit (cardIx <> " = lshr i64 " <> ix <> ", " <> tshow (rCardBits rts))
          cardsA <- fresh "cards"
          emit (cardsA <> " = add i64 " <> count <> ", " <> tshow (rPtrsHeader rts))
          cardsP <- fresh "cards.p"
          emit (cardsP <> " = getelementptr i64, ptr " <> arrP <> ", i64 " <> cardsA)
          cardP <- fresh "card.p"
          emit (cardP <> " = getelementptr i8, ptr " <> cardsP <> ", i64 " <> cardIx)
          emit ("store i8 1, ptr " <> cardP)
          poolConstant fe d unitIx
        _ -> do
          valp <- fresh "val"
          emit (valp <> " = load i64, ptr " <> ep)
          Pair u b <- valFields fe valp slow
          storeU (d + 1) u
          storeB (d + 1) b

-- | The array and ref builtins done by C helpers, and what each is.
data ArrayOp
  = -- | size of a byte array (kind 0 mutable, 1 immutable)
    BSize Int
  | -- | read of width bytes, big-endian?, from a byte array of this kind
    BRead Int Bool Int
  | -- | write of width bytes, big-endian?
    BWrite Int Bool
  | -- | copyTo! between pointer arrays (source kind) or byte arrays
    PCopy Int
  | BCopy Int
  | -- | freeze! (True) or freeze of a slice
    PFreeze Bool
  | BFreeze Bool
  | ToBytes
  | FromBytes
  | -- | a new pointer array, with an initial value or the empty one
    PNew Bool
  | -- | a new byte array: filled from an argument?, pinned?
    BNew Bool Bool
  | -- | PinnedByteArray.cast: the same wrapper
    Cast
  | -- | PinnedByteArray.contents
    Contents
  | -- | size, read and write of a packed numeric array (Floats, Ints and
    -- Nats and Bits inline; an index out of range goes to the call-out), of
    -- a mutable (False) or an immutable (True) one
    NSize Bool
  | NRead Bool
  | NWrite

arrayForeign :: ForeignFunc -> Maybe ArrayOp
arrayForeign = \case
  MutableByteArray_size -> Just (BSize 0)
  ImmutableByteArray_size -> Just (BSize 1)
  MutableByteArray_read8 -> Just (BRead 1 True 0)
  MutableByteArray_read16be -> Just (BRead 2 True 0)
  MutableByteArray_read24be -> Just (BRead 3 True 0)
  MutableByteArray_read32be -> Just (BRead 4 True 0)
  MutableByteArray_read40be -> Just (BRead 5 True 0)
  MutableByteArray_read64be -> Just (BRead 8 True 0)
  MutableByteArray_read16le -> Just (BRead 2 False 0)
  MutableByteArray_read24le -> Just (BRead 3 False 0)
  MutableByteArray_read32le -> Just (BRead 4 False 0)
  MutableByteArray_read40le -> Just (BRead 5 False 0)
  MutableByteArray_read64le -> Just (BRead 8 False 0)
  ImmutableByteArray_read8 -> Just (BRead 1 True 1)
  ImmutableByteArray_read16be -> Just (BRead 2 True 1)
  ImmutableByteArray_read24be -> Just (BRead 3 True 1)
  ImmutableByteArray_read32be -> Just (BRead 4 True 1)
  ImmutableByteArray_read40be -> Just (BRead 5 True 1)
  ImmutableByteArray_read64be -> Just (BRead 8 True 1)
  ImmutableByteArray_read16le -> Just (BRead 2 False 1)
  ImmutableByteArray_read24le -> Just (BRead 3 False 1)
  ImmutableByteArray_read32le -> Just (BRead 4 False 1)
  ImmutableByteArray_read40le -> Just (BRead 5 False 1)
  ImmutableByteArray_read64le -> Just (BRead 8 False 1)
  MutableByteArray_write8 -> Just (BWrite 1 True)
  MutableByteArray_write16be -> Just (BWrite 2 True)
  MutableByteArray_write32be -> Just (BWrite 4 True)
  MutableByteArray_write64be -> Just (BWrite 8 True)
  MutableByteArray_write16le -> Just (BWrite 2 False)
  MutableByteArray_write32le -> Just (BWrite 4 False)
  MutableByteArray_write64le -> Just (BWrite 8 False)
  MutableArray_copyTo_force -> Just (PCopy 0)
  ImmutableArray_copyTo_force -> Just (PCopy 1)
  MutableByteArray_copyTo_force -> Just (BCopy 0)
  ImmutableByteArray_copyTo_force -> Just (BCopy 1)
  MutableArray_freeze_force -> Just (PFreeze True)
  MutableArray_freeze -> Just (PFreeze False)
  MutableByteArray_freeze_force -> Just (BFreeze True)
  MutableByteArray_freeze -> Just (BFreeze False)
  ImmutableByteArray_toBytes -> Just ToBytes
  ImmutableByteArray_fromBytes -> Just FromBytes
  Scope_array -> Just (PNew False)
  IO_array -> Just (PNew False)
  Scope_arrayOf -> Just (PNew True)
  IO_arrayOf -> Just (PNew True)
  Scope_bytearray -> Just (BNew False False)
  IO_bytearray -> Just (BNew False False)
  Scope_bytearrayOf -> Just (BNew True False)
  IO_bytearrayOf -> Just (BNew True False)
  Scope_pinnedByteArray -> Just (BNew False True)
  IO_pinnedByteArray -> Just (BNew False True)
  Scope_pinnedByteArrayOf -> Just (BNew True True)
  IO_pinnedByteArrayOf -> Just (BNew True True)
  PinnedByteArray_cast -> Just Cast
  PinnedByteArray_contents -> Just Contents
  MutablePrimitiveArray_size -> Just (NSize False)
  MutablePrimitiveArray_read -> Just (NRead False)
  PrimitiveArray_size -> Just (NSize True)
  PrimitiveArray_read -> Just (NRead True)
  MutablePrimitiveArray_write -> Just NWrite
  _ -> Nothing

-- | The foreign functions whose result is unit (they need the constant).
-- | The array builtins that fill a new array with the empty value.
emptyArrayForeign :: [ForeignFunc]
emptyArrayForeign = [f | f <- [minBound .. maxBound], Just (PNew False) <- [arrayForeign f]]

unitForeign :: [ForeignFunc]
unitForeign =
  [f | f <- [minBound .. maxBound], Just op <- [arrayForeign f], givesUnit op]
    <> [f | f <- [minBound .. maxBound], Just (PtrOp _ _ True) <- [ptrForeign f]]
  where
    givesUnit = \case
      BWrite {} -> True
      NWrite -> True
      PCopy _ -> True
      BCopy _ -> True
      _ -> False

-- ---------------------------------------------------------------------------
-- FFI pointers

-- | What a @Ptr@ element is: a signed or unsigned integer of so many bytes,
-- a 32- or 64-bit float, or another pointer.
data PtrElem = PInt Int | PNat Int | PFloat32 | PFloat64 | PPtr

-- | A read or write (the last flag) through a @Ptr@, at an element index
-- (the middle flag) or at the pointer itself.
data PtrOp = PtrOp !PtrElem !Bool !Bool

-- | The @FFI.Ptr@ reads and writes: the loads and stores the Haskell
-- @peek@/@poke@ and @peekElemOff@/@pokeElemOff@ make, with the same
-- widening and narrowing as the foreign conventions (sign extension for
-- the @Int@s, zero extension for the @Nat@s, truncation on a write,
-- @Float32@ through a double). Allocation and freeing stay call-outs.
ptrForeign :: ForeignFunc -> Maybe PtrOp
ptrForeign = \case
  FFI_Ptr_Int8_get -> Just (PtrOp (PInt 1) False False)
  FFI_Ptr_Int8_getAt -> Just (PtrOp (PInt 1) True False)
  FFI_Ptr_Int8_set -> Just (PtrOp (PInt 1) False True)
  FFI_Ptr_Int8_setAt -> Just (PtrOp (PInt 1) True True)
  FFI_Ptr_Int16_get -> Just (PtrOp (PInt 2) False False)
  FFI_Ptr_Int16_getAt -> Just (PtrOp (PInt 2) True False)
  FFI_Ptr_Int16_set -> Just (PtrOp (PInt 2) False True)
  FFI_Ptr_Int16_setAt -> Just (PtrOp (PInt 2) True True)
  FFI_Ptr_Int32_get -> Just (PtrOp (PInt 4) False False)
  FFI_Ptr_Int32_getAt -> Just (PtrOp (PInt 4) True False)
  FFI_Ptr_Int32_set -> Just (PtrOp (PInt 4) False True)
  FFI_Ptr_Int32_setAt -> Just (PtrOp (PInt 4) True True)
  FFI_Ptr_Int_get -> Just (PtrOp (PInt 8) False False)
  FFI_Ptr_Int_getAt -> Just (PtrOp (PInt 8) True False)
  FFI_Ptr_Int_set -> Just (PtrOp (PInt 8) False True)
  FFI_Ptr_Int_setAt -> Just (PtrOp (PInt 8) True True)
  FFI_Ptr_Nat8_get -> Just (PtrOp (PNat 1) False False)
  FFI_Ptr_Nat8_getAt -> Just (PtrOp (PNat 1) True False)
  FFI_Ptr_Nat8_set -> Just (PtrOp (PNat 1) False True)
  FFI_Ptr_Nat8_setAt -> Just (PtrOp (PNat 1) True True)
  FFI_Ptr_Nat16_get -> Just (PtrOp (PNat 2) False False)
  FFI_Ptr_Nat16_getAt -> Just (PtrOp (PNat 2) True False)
  FFI_Ptr_Nat16_set -> Just (PtrOp (PNat 2) False True)
  FFI_Ptr_Nat16_setAt -> Just (PtrOp (PNat 2) True True)
  FFI_Ptr_Nat32_get -> Just (PtrOp (PNat 4) False False)
  FFI_Ptr_Nat32_getAt -> Just (PtrOp (PNat 4) True False)
  FFI_Ptr_Nat32_set -> Just (PtrOp (PNat 4) False True)
  FFI_Ptr_Nat32_setAt -> Just (PtrOp (PNat 4) True True)
  FFI_Ptr_Nat_get -> Just (PtrOp (PNat 8) False False)
  FFI_Ptr_Nat_getAt -> Just (PtrOp (PNat 8) True False)
  FFI_Ptr_Nat_set -> Just (PtrOp (PNat 8) False True)
  FFI_Ptr_Nat_setAt -> Just (PtrOp (PNat 8) True True)
  FFI_Ptr_Float32_get -> Just (PtrOp (PFloat32) False False)
  FFI_Ptr_Float32_getAt -> Just (PtrOp (PFloat32) True False)
  FFI_Ptr_Float32_set -> Just (PtrOp (PFloat32) False True)
  FFI_Ptr_Float32_setAt -> Just (PtrOp (PFloat32) True True)
  FFI_Ptr_Float_get -> Just (PtrOp (PFloat64) False False)
  FFI_Ptr_Float_getAt -> Just (PtrOp (PFloat64) True False)
  FFI_Ptr_Float_set -> Just (PtrOp (PFloat64) False True)
  FFI_Ptr_Float_setAt -> Just (PtrOp (PFloat64) True True)
  FFI_Ptr_Ptr_get -> Just (PtrOp (PPtr) False False)
  FFI_Ptr_Ptr_getAt -> Just (PtrOp (PPtr) True False)
  FFI_Ptr_Ptr_set -> Just (PtrOp (PPtr) False True)
  FFI_Ptr_Ptr_setAt -> Just (PtrOp (PPtr) True True)
  _ -> Nothing

-- | A pointer read or write. The pointer is the address inside the
-- @WrapPtr@ wrapper of the @Foreign@ closure in the first slot (unwrapped
-- as the array wrappers are); the element address is that plus the index
-- times the width. A read of a pointer wraps the address it loads through
-- a C helper that allocates the two closures. Nothing is checked about the
-- address, as nothing is in the interpreter.
genPtrOp :: FnEnv -> Int -> PtrOp -> Deque Int -> GInstr (RComb Val) -> MSection -> Gen ()
genPtrOp fe d (PtrOp el indexed write) srcs instr sect = do
  slow <- callOutExit True fe d instr sect
  let width = case el of
        PInt w -> w
        PNat w -> w
        PFloat32 -> 4
        PFloat64 -> 8
        PPtr -> 8
      ity = "i" <> tshow (8 * width)
      unitIx = Map.lookup (KeyEnum TT.unitTag) (envPool (feEnv fe))
      shape = case (D.toList srcs, indexed, write) of
        ([kp], False, False) -> Just (kp, Nothing, Nothing)
        ([kp, ki], True, False) -> Just (kp, Just ki, Nothing)
        ([kp, kv], False, True) -> Just (kp, Nothing, Just kv)
        ([kp, ki, kv], True, True) -> Just (kp, Just ki, Just kv)
        _ -> Nothing
  case shape of
    Just (kp, mki, mkv) | not write || isJust unitIx -> do
      addr <- ptrAddress fe slow kp
      ea <- case mki of
        Nothing -> pure addr
        Just ki -> do
          ix <- loadU ki
          off <- binop "mul" ix (tshow width)
          binop "add" addr off
      ep <- fresh "elem.p"
      emit (ep <> " = inttoptr i64 " <> ea <> " to ptr")
      case mkv of
        Nothing -> case el of
          PPtr -> do
            a <- fresh "addr"
            emit (a <> " = load i64, ptr " <> ep <> ", align 1")
            listHelper d slow ("@unison_jit_wrap_ptr(ptr %ctx, i64 " <> a <> ")")
          PFloat32 -> do
            f <- fresh "f32"
            emit (f <> " = load float, ptr " <> ep <> ", align 1")
            f64 <- fresh "f64"
            emit (f64 <> " = fpext float " <> f <> " to double")
            v <- fresh "bits"
            emit (v <> " = bitcast double " <> f64 <> " to i64")
            result fe d (feTagFloat fe) v
          PFloat64 -> do
            v <- fresh "bits"
            emit (v <> " = load i64, ptr " <> ep <> ", align 1")
            result fe d (feTagFloat fe) v
          PInt w -> do
            v <- loadInt ep w "sext"
            result fe d (feTagInt fe) v
          PNat w -> do
            v <- loadInt ep w "zext"
            result fe d (feTagNat fe) v
        Just kv -> do
          case el of
            PPtr -> do
              a <- ptrAddress fe slow kv
              emit ("store i64 " <> a <> ", ptr " <> ep <> ", align 1")
            PFloat32 -> do
              u <- loadU kv
              f64 <- fresh "f64"
              emit (f64 <> " = bitcast i64 " <> u <> " to double")
              f <- fresh "f32"
              emit (f <> " = fptrunc double " <> f64 <> " to float")
              emit ("store float " <> f <> ", ptr " <> ep <> ", align 1")
            _ -> do
              u <- loadU kv
              v <-
                if width == 8
                  then pure u
                  else do
                    t <- fresh "narrow"
                    emit (t <> " = trunc i64 " <> u <> " to " <> ity)
                    pure t
              emit ("store " <> ity <> " " <> v <> ", ptr " <> ep <> ", align 1")
          forM_ unitIx (poolConstant fe d)
    _ -> do
      emit ("br label %" <> slow)
      startBlock "unreachable.ptr"
  where
    loadInt ep w ext = do
      let ity = "i" <> tshow (8 * w)
      raw <- fresh "raw"
      emit (raw <> " = load " <> ity <> ", ptr " <> ep <> ", align 1")
      if w == 8
        then pure raw
        else do
          v <- fresh "wide"
          emit (v <> " = " <> ext <> " " <> ity <> " " <> raw <> " to i64")
          pure v

-- | The address held by the @Ptr@ in slot @k@: a @Foreign@ closure around
-- a @WrapPtr@ whose one field is the address. Anything else goes to @slow@.
ptrAddress :: FnEnv -> Text -> Int -> Gen Text
ptrAddress fe slow k = do
  let ls = envLayouts (feEnv fe)
  p <- loadB k
  raw <- fresh "raw"
  emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
  fo <- taggedObject "foreign" raw (lForeignInfo ls) slow
  wrapped <- loadAt fo "wrap" "i64" (lHeaderBytes ls)
  w <- taggedObjectTag "ptr" wrapped (lPtrWrap ls) slow
  loadAt w "addr" "i64" (lHeaderBytes ls)

-- | Generates one of the array builtins above from its argument slots. A
-- helper that says "not handled" (a wrong closure, an index out of bounds,
-- which the interpreter then reports) sends the code to the call-out.
genArrayForeign :: FnEnv -> Int -> ArrayOp -> Deque Int -> GInstr (RComb Val) -> MSection -> Gen ()
genArrayForeign fe d op srcs instr sect = do
  slow <- callOutExit True fe d instr sect
  let ls = envLayouts (feEnv fe)
      bool b = if b then "1" else "0"
      unitIx = Map.lookup (KeyEnum TT.unitTag) (envPool (feEnv fe))
      unitResult call = case unitIx of
        Just ix -> unitHelper fe d slow ix call
        Nothing -> emit ("br label %" <> slow) >> startBlock "unreachable.unit" >> pure ()
  case (op, srcs) of
    (BSize kind, ka :<| Empty) -> do
      Pair _ size <- byteArray fe slow ka kind
      result fe d (feTagNat fe) size
    (NSize imm, ka :<| Empty) -> do
      Pair _ h <- primArray fe slow imm ka
      len <- binop "lshr" h "4"
      result fe d (feTagNat fe) len
    (NRead imm, ka :<| ki :<| Empty) -> do
      Pair arr h <- primArray fe slow imm ka
      i <- loadU ki
      tag <- primInBounds slow h i
      kind <- binop "and" tag "3"
      wordsL <- freshLabel "pwords"
      bitsL <- freshLabel "pbits"
      joinL <- freshLabel "pread.done"
      -- the type tag from the kind: 0 Floats, 1 Ints, 2 Nats
      isF <- fresh "isf"
      emit (isF <> " = icmp eq i64 " <> kind <> ", 0")
      isI <- fresh "isi"
      emit (isI <> " = icmp eq i64 " <> kind <> ", 1")
      let done v = do
            t1 <- fresh "tag"
            emit (t1 <> " = select i1 " <> isI <> ", ptr " <> feTagInt fe <> ", ptr " <> feTagNat fe)
            t <- fresh "tag"
            emit (t <> " = select i1 " <> isF <> ", ptr " <> feTagFloat fe <> ", ptr " <> t1)
            result fe d t v
            emit ("br label %" <> joinL)
      -- by what the header says of the elements: words, bits, or
      -- elements stored in 32, 16 or 8 bits, widened here
      narrow <- primNarrowSwitch tag wordsL bitsL slow
      startBlock wordsL
      p <- primElem fe arr i
      v <- fresh "elem"
      emit (v <> " = load i64, ptr " <> p <> ", align 8")
      done v
      forM_ narrow \(Pair bits l) -> do
        startBlock l
        let ity = "i" <> tshow bits
        np <- primNarrowElem fe arr i bits
        raw <- fresh "nelem"
        emit (raw <> " = load " <> ity <> ", ptr " <> np <> ", align " <> tshow (bits `div` 8))
        z <- fresh "zext"
        emit (z <> " = zext " <> ity <> " " <> raw <> " to i64")
        sx <- fresh "sext"
        emit (sx <> " = sext " <> ity <> " " <> raw <> " to i64")
        n <- fresh "nint"
        emit (n <> " = select i1 " <> isI <> ", i64 " <> sx <> ", i64 " <> z)
        v' <- case bits of
          -- (a Float in 32 bits widens exactly)
          32 -> do
            f <- fresh "f32"
            emit (f <> " = bitcast i32 " <> raw <> " to float")
            dd <- fresh "f64"
            emit (dd <> " = fpext float " <> f <> " to double")
            w <- fresh "fbits"
            emit (w <> " = bitcast double " <> dd <> " to i64")
            sel <- fresh "nval"
            emit (sel <> " = select i1 " <> isF <> ", i64 " <> w <> ", i64 " <> n)
            pure sel
          16 -> do
            -- (a call only for a Float: its widening is a function's)
            fl <- freshLabel "phalf"
            il <- freshLabel "pint16"
            emit ("br i1 " <> isF <> ", label %" <> fl <> ", label %" <> il)
            startBlock fl
            w <- fresh "hbits"
            emit (w <> " = call i64 @unison_jit_f16_widen(i64 " <> z <> ")")
            done w
            startBlock il
            pure n
          _ -> pure n
        done v'
      -- a Bits element: bit i mod 64 of word i / 64, as the boolean closure
      startBlock bitsL
      Pair wp sh <- primBit fe arr i
      w <- fresh "bword"
      emit (w <> " = load i64, ptr " <> wp <> ", align 8")
      shifted <- binop "lshr" w sh
      bit <- binop "and" shifted "1"
      c <- fresh "bit"
      emit (c <> " = icmp ne i64 " <> bit <> ", 0")
      bc <- boolClosure c
      storeU (d + 1) "-1"
      storeB (d + 1) bc
      emit ("br label %" <> joinL)
      startBlock joinL
    (NWrite, ka :<| ki :<| kv :<| Empty) | Just ux <- unitIx -> do
      Pair arr h <- primArray fe slow False ka
      i <- loadU ki
      tag <- primInBounds slow h i
      wordsL <- freshLabel "pwords"
      bitsL <- freshLabel "pbits"
      joinL <- freshLabel "pwrite.done"
      narrow <- primNarrowSwitch tag wordsL bitsL slow
      startBlock wordsL
      v <- loadU kv
      p <- primElem fe arr i
      emit ("store i64 " <> v <> ", ptr " <> p <> ", align 8")
      emit ("br label %" <> joinL)
      -- an element stored in fewer bits: the low bits of an Int or a Nat,
      -- a Float rounded once to the nearest of the width
      forM_ narrow \(Pair bits l) -> do
        startBlock l
        let ity = "i" <> tshow bits
        nv <- loadU kv
        kind <- binop "and" tag "3"
        isF <- fresh "isf"
        emit (isF <> " = icmp eq i64 " <> kind <> ", 0")
        low <- fresh "low"
        emit (low <> " = trunc i64 " <> nv <> " to " <> ity)
        n <- case bits of
          32 -> do
            dd <- fresh "f64"
            emit (dd <> " = bitcast i64 " <> nv <> " to double")
            f <- fresh "f32"
            emit (f <> " = fptrunc double " <> dd <> " to float")
            w <- fresh "fbits"
            emit (w <> " = bitcast float " <> f <> " to i32")
            sel <- fresh "nval"
            emit (sel <> " = select i1 " <> isF <> ", i32 " <> w <> ", i32 " <> low)
            pure sel
          16 -> do
            -- (a call only for a Float: its rounding is a function's)
            fl <- freshLabel "phalf"
            il <- freshLabel "pint16"
            emit ("br i1 " <> isF <> ", label %" <> fl <> ", label %" <> il)
            startBlock fl
            hw <- fresh "hbits"
            emit (hw <> " = call i64 @unison_jit_f16_narrow(i64 " <> nv <> ")")
            h16 <- fresh "h16"
            emit (h16 <> " = trunc i64 " <> hw <> " to i16")
            hp <- primNarrowElem fe arr i bits
            emit ("store i16 " <> h16 <> ", ptr " <> hp <> ", align 2")
            emit ("br label %" <> joinL)
            startBlock il
            pure low
          _ -> pure low
        np <- primNarrowElem fe arr i bits
        emit ("store " <> ity <> " " <> n <> ", ptr " <> np <> ", align " <> tshow (bits `div` 8))
        emit ("br label %" <> joinL)
      -- a Bits element: set or clear bit i mod 64 of word i / 64
      startBlock bitsL
      c <- loadBoolean fe kv slow
      Pair wp sh <- primBit fe arr i
      w <- fresh "bword"
      emit (w <> " = load i64, ptr " <> wp <> ", align 8")
      mask <- binop "shl" "1" sh
      notMask <- binop "xor" mask "-1"
      cleared <- binop "and" w notMask
      one <- fresh "bitw"
      emit (one <> " = zext i1 " <> c <> " to i64")
      setv <- binop "shl" one sh
      w' <- binop "or" cleared setv
      emit ("store i64 " <> w' <> ", ptr " <> wp <> ", align 8")
      emit ("br label %" <> joinL)
      startBlock joinL
      poolConstant fe d ux
    (BRead width be kind, ka :<| ki :<| Empty) -> do
      Pair arr size <- byteArray fe slow ka kind
      i <- loadU ki
      p <- byteArrayElem fe slow arr size i width
      let ity = "i" <> tshow (8 * width)
      raw <- fresh "raw"
      emit (raw <> " = load " <> ity <> ", ptr " <> p <> ", align 1")
      v <-
        if width == 8
          then if be then bswap "i64" raw else pure raw
          else do
            -- an odd width has no bswap of its own: swap the 64-bit extension
            -- and shift the bytes down
            wide <- fresh "wide"
            emit (wide <> " = zext " <> ity <> " " <> raw <> " to i64")
            if not be
              then pure wide
              else do
                swapped <- bswap "i64" wide
                binop "lshr" swapped (tshow (64 - 8 * width))
      result fe d (feTagNat fe) v
    (BWrite width be, ka :<| ki :<| kv :<| Empty) | Just ux <- unitIx -> do
      Pair arr size <- byteArray fe slow ka 0
      i <- loadU ki
      v <- loadU kv
      p <- byteArrayElem fe slow arr size i width
      let ity = "i" <> tshow (8 * width)
          trunc x = do
            n <- fresh "narrow"
            emit (n <> " = trunc i64 " <> x <> " to " <> ity)
            pure n
      -- the low `width` bytes of the value, swapped to the front for big-endian
      narrow <- case (be, width) of
        (False, 8) -> pure v
        (False, _) -> trunc v
        (True, 8) -> bswap "i64" v
        (True, _) -> bswap "i64" v >>= \sw -> binop "lshr" sw (tshow (64 - 8 * width)) >>= trunc
      emit ("store " <> ity <> " " <> narrow <> ", ptr " <> p <> ", align 1")
      poolConstant fe d ux
    (PCopy kind, kd :<| kdo :<| ks :<| kso :<| kl :<| Empty) -> do
      dst <- loadB kd
      doff <- loadU kdo
      src <- loadB ks
      soff <- loadU kso
      l <- loadU kl
      unitResult ("@unison_jit_parray_copy(ptr " <> dst <> ", i64 " <> doff <> ", ptr " <> src <> ", i64 " <> soff <> ", i64 " <> l <> ", i64 " <> tshow kind <> ")")
    (BCopy kind, kd :<| kdo :<| ks :<| kso :<| kl :<| Empty) -> do
      dst <- loadB kd
      doff <- loadU kdo
      src <- loadB ks
      soff <- loadU kso
      l <- loadU kl
      unitResult ("@unison_jit_barray_copy(ptr " <> dst <> ", i64 " <> doff <> ", ptr " <> src <> ", i64 " <> soff <> ", i64 " <> l <> ", i64 " <> tshow kind <> ")")
    (PFreeze True, ka :<| Empty) -> do
      a <- loadB ka
      listHelper d slow ("@unison_jit_parray_freeze(ptr %ctx, ptr " <> a <> ", i64 0, i64 0, i64 1)")
    (PFreeze False, ka :<| ko :<| kl :<| Empty) -> do
      a <- loadB ka
      off <- loadU ko
      l <- loadU kl
      listHelper d slow ("@unison_jit_parray_freeze(ptr %ctx, ptr " <> a <> ", i64 " <> off <> ", i64 " <> l <> ", i64 0)")
    (BFreeze True, ka :<| Empty) -> do
      a <- loadB ka
      listHelper d slow ("@unison_jit_barray_freeze(ptr %ctx, ptr " <> a <> ", i64 0, i64 0, i64 1)")
    (BFreeze False, ka :<| ko :<| kl :<| Empty) -> do
      a <- loadB ka
      off <- loadU ko
      l <- loadU kl
      listHelper d slow ("@unison_jit_barray_freeze(ptr %ctx, ptr " <> a <> ", i64 " <> off <> ", i64 " <> l <> ", i64 0)")
    (ToBytes, ka :<| ko :<| kl :<| Empty) -> do
      a <- loadB ka
      off <- loadU ko
      l <- loadU kl
      listHelper d slow ("@unison_jit_barray_to_bytes(ptr %ctx, ptr " <> a <> ", i64 " <> off <> ", i64 " <> l <> ")")
    (FromBytes, kb :<| Empty) -> do
      b <- loadB kb
      listHelper d slow ("@unison_jit_barray_from_bytes(ptr %ctx, ptr " <> b <> ")")
    (PNew False, kn :<| Empty)
      | Just emptyIx <- Map.lookup KeyEmptyVal (envPool (feEnv fe)) -> do
          n <- loadU kn
          e <- poolValue emptyIx
          listHelper d slow ("@unison_jit_parray_new(ptr %ctx, i64 " <> n <> ", i64 0, i64 0, ptr " <> e <> ")")
    (PNew True, kv :<| kn :<| Empty) -> do
      u <- loadU kv
      b <- loadB kv
      requireTagged slow (D.singleton b)
      n <- loadU kn
      listHelper d slow ("@unison_jit_parray_new(ptr %ctx, i64 " <> n <> ", i64 1, i64 " <> u <> ", ptr " <> b <> ")")
    (BNew False pinned, kn :<| Empty) -> do
      n <- loadU kn
      -- zeroed, as the interpreter's are
      listHelper d slow ("@unison_jit_barray_new(ptr %ctx, i64 " <> n <> ", i64 0, i64 " <> bool pinned <> ")")
    (BNew True pinned, kf :<| kn :<| Empty) -> do
      f <- loadU kf
      -- the fill is a Word8: the low byte of the Nat
      byte <- fresh "fill"
      emit (byte <> " = and i64 " <> f <> ", 255")
      n <- loadU kn
      listHelper d slow ("@unison_jit_barray_new(ptr %ctx, i64 " <> n <> ", i64 " <> byte <> ", i64 " <> bool pinned <> ")")
    (Cast, ka :<| Empty) -> do
      -- the same closure, once it is known to be a mutable byte array
      p <- loadB ka
      raw <- fresh "raw"
      emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
      fo <- taggedObject "foreign" raw (lForeignInfo ls) slow
      wrapped <- loadAt fo "wrap" "i64" (lHeaderBytes ls)
      _ <- taggedObjectTag "mbarray" wrapped (lMutableByteArrayWrap ls) slow
      storeU (d + 1) "-1"
      storeB (d + 1) p
    (Contents, ka :<| Empty) -> do
      a <- loadB ka
      listHelper d slow ("@unison_jit_barray_contents(ptr %ctx, ptr " <> a <> ")")
    _ -> do
      -- an argument shape the generator doesn't expect: the interpreter's
      emit ("br label %" <> slow)
      startBlock "unreachable.array"

-- | The @ByteArray#@ (kind 1) or @MutableByteArray#@ (kind 0) wrapped by the
-- closure in the slot, as its untagged address and its byte count; anything
-- else (a closure that isn't @Foreign (Wrap arr)@ for the right wrapper)
-- goes to @slow@. What the C helpers' @barray_of@ does, as generated code.
byteArray :: FnEnv -> Text -> Int -> Int -> Gen (Pair Text Text)
byteArray fe slow ka kind = do
  let ls = envLayouts (feEnv fe)
      rts = envRts (feEnv fe)
      wrap = if kind == 0 then lMutableByteArrayWrap ls else lByteArrayWrap ls
  p <- loadB ka
  raw <- fresh "raw"
  emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
  fo <- taggedObject "foreign" raw (lForeignInfo ls) slow
  wrapped <- loadAt fo "wrap" "i64" (lHeaderBytes ls)
  w <- taggedObjectTag "barray" wrapped wrap slow
  arr <- loadAt w "arr" "i64" (lHeaderBytes ls)
  size <- loadAt arr "bytes" "i64" (8 * rBytesCount rts)
  pure (Pair arr size)

-- | A packed numeric array (Unison.Runtime.PrimitiveArray): the address of its
-- first element and its header word without the view bit (the kind in the
-- low two bits, the width an element is stored in in the next two, the
-- length above), or @slow@ if the value is not one: a mutable one, or an
-- immutable one (@imm@), which has the same bytes. A view's elements are
-- at the address after its header word; anyone else's follow the header.
primArray :: FnEnv -> Text -> Bool -> Int -> Gen (Pair Text Text)
primArray fe slow imm ka = do
  let ls = envLayouts (feEnv fe)
      rts = envRts (feEnv fe)
  p <- loadB ka
  raw <- fresh "raw"
  emit (raw <> " = ptrtoint ptr " <> p <> " to i64")
  fo <- taggedObject "foreign" raw (lForeignInfo ls) slow
  wrapped <- loadAt fo "wrap" "i64" (lHeaderBytes ls)
  w <- taggedObjectTag "parray" wrapped (if imm then lPrimArrayWrap ls else lMutablePrimArrayWrap ls) slow
  arr <- loadAt w "arr" "i64" (lHeaderBytes ls)
  raw <- loadAt arr "phdr" "i64" (8 * rBytesHeader rts)
  own <- binop "add" arr (tshow (8 * (rBytesHeader rts + 1)))
  isView <- fresh "pview"
  emit (isView <> " = icmp slt i64 " <> raw <> ", 0")
  -- (a view's address, on a branch of its own: an array that isn't a
  -- view pays no load for it)
  from <- curLabel
  viewL <- freshLabel "pview.at"
  joinL <- freshLabel "pview.done"
  emit ("br i1 " <> isView <> ", label %" <> viewL <> ", label %" <> joinL <> unlikely)
  startBlock viewL
  atP <- fresh "pview.p"
  emit (atP <> " = inttoptr i64 " <> own <> " to ptr")
  addr <- fresh "pview.addr"
  emit (addr <> " = load i64, ptr " <> atP <> ", align 8")
  emit ("br label %" <> joinL)
  startBlock joinL
  base <- fresh "pbase"
  emit (base <> " = phi i64 [ " <> own <> ", %" <> from <> " ], [ " <> addr <> ", %" <> viewL <> " ]")
  h <- binop "and" raw "9223372036854775807"
  pure (Pair base h)

-- | Index @i@ is in range, else @slow@; the header's low four bits: the
-- kind (3 for Bits) and, above it, the width (0 for 64 bits).
primInBounds :: Text -> Text -> Text -> Gen Text
primInBounds slow h i = do
  len <- binop "lshr" h "4"
  oob <- fresh "oob"
  emit (oob <> " = icmp uge i64 " <> i <> ", " <> len)
  branchIf "pinbounds" oob slow
  binop "and" h "15"

-- | Branches on an array's kind and width (the header's low four bits):
-- to @wordsL@ for Floats, Ints and Nats stored in 64 bits, to @bitsL@ for
-- Bits, to one of the labels given back for elements stored in so many
-- bits (32, 16 or 8), and to @other@ for a header that says none of
-- these.
primNarrowSwitch :: Text -> Text -> Text -> Text -> Gen [Pair Int Text]
primNarrowSwitch tag wordsL bitsL other = do
  l32 <- freshLabel "p32"
  l16 <- freshLabel "p16"
  l8 <- freshLabel "p8"
  let to t l = "i64 " <> tshow (t :: Int) <> ", label %" <> l
      cases =
        [to 3 bitsL]
          ++ [to t l32 | t <- [4, 5, 6]]
          ++ [to t l16 | t <- [8, 9, 10]]
          ++ [to t l8 | t <- [13, 14]]
  -- (words first, as one test: nearly every array is of words)
  isWords <- fresh "iswords"
  emit (isWords <> " = icmp ult i64 " <> tag <> ", 3")
  restL <- freshLabel "pstored"
  emit ("br i1 " <> isWords <> ", label %" <> wordsL <> ", label %" <> restL <> ", !prof !1")
  startBlock restL
  emit ("switch i64 " <> tag <> ", label %" <> other <> " [ " <> intercalateT " " (D.fromList cases) <> " ]")
  pure [Pair 32 l32, Pair 16 l16, Pair 8 l8]

-- | A pointer to element @i@ of a packed array whose elements are stored
-- in so many bits.
primNarrowElem :: FnEnv -> Text -> Text -> Int -> Gen Text
primNarrowElem _ base i bits = do
  baseP <- fresh "pnarrow.base"
  emit (baseP <> " = inttoptr i64 " <> base <> " to ptr")
  ep <- fresh "pnarrow.p"
  emit (ep <> " = getelementptr i" <> tshow bits <> ", ptr " <> baseP <> ", i64 " <> i)
  pure ep

-- | For element @i@ of a Bits array: a pointer to the word holding it
-- (word @i / 64@ of the elements) and its bit's position in that word.
primBit :: FnEnv -> Text -> Text -> Gen (Pair Text Text)
primBit fe arr i = do
  wi <- binop "lshr" i "6"
  wp <- primElem fe arr wi
  sh <- binop "and" i "63"
  pure (Pair wp sh)

-- | The boolean closure for an i1, from the pool.
boolClosure :: Text -> Gen Text
boolClosure c = do
  pool <- fresh "pool"
  emit (pool <> " = load ptr, ptr %pool.a")
  ta <- fresh "true.a"
  emit (ta <> " = getelementptr ptr, ptr " <> pool <> ", i64 " <> tshow poolIndexTrue)
  t <- fresh "true"
  emit (t <> " = load ptr, ptr " <> ta)
  fa <- fresh "false.a"
  emit (fa <> " = getelementptr ptr, ptr " <> pool <> ", i64 " <> tshow poolIndexFalse)
  f <- fresh "false"
  emit (f <> " = load ptr, ptr " <> fa)
  p <- fresh "bool"
  emit (p <> " = select i1 " <> c <> ", ptr " <> t <> ", ptr " <> f)
  pure p

-- | A pointer to element @i@ (a word) of a packed numeric array.
primElem :: FnEnv -> Text -> Text -> Gen Text
primElem _ base i = do
  arrP <- fresh "parr.p"
  emit (arrP <> " = inttoptr i64 " <> base <> " to ptr")
  ep <- fresh "pelem.p"
  emit (ep <> " = getelementptr i64, ptr " <> arrP <> ", i64 " <> i)
  pure ep

-- | A pointer to byte @i@ of the array, once @width@ bytes from there are
-- within its @size@ bytes (else @slow@). The check is the one the Haskell
-- primitives make: @i + width > size@ or, should that sum wrap, @i > size@.
byteArrayElem :: FnEnv -> Text -> Text -> Text -> Text -> Int -> Gen Text
byteArrayElem fe slow arr size i width = do
  let rts = envRts (feEnv fe)
  end <- binop "add" i (tshow width)
  past <- fresh "past"
  emit (past <> " = icmp ugt i64 " <> end <> ", " <> size)
  wrapped <- fresh "wrapped"
  emit (wrapped <> " = icmp ugt i64 " <> i <> ", " <> size)
  oob <- fresh "oob"
  emit (oob <> " = or i1 " <> past <> ", " <> wrapped)
  branchIf "inbounds" oob slow
  arrP <- fresh "arr.p"
  emit (arrP <> " = inttoptr i64 " <> arr <> " to ptr")
  off <- binop "add" i (tshow (8 * rBytesHeader rts))
  ep <- fresh "elem.p"
  emit (ep <> " = getelementptr i8, ptr " <> arrP <> ", i64 " <> off)
  pure ep

-- | @llvm.bswap@ of the value, at the given integer type.
bswap :: Text -> Text -> Gen Text
bswap ty v = do
  r <- fresh "swapped"
  emit (r <> " = call " <> ty <> " @llvm.bswap." <> ty <> "(" <> ty <> " " <> v <> ")")
  pure r

-- | Calls a helper that returns 1 when it did the job and gives unit; the
-- call-out otherwise.
unitHelper :: FnEnv -> Int -> Text -> Int -> Text -> Gen ()
unitHelper fe d slow unitIx call = do
  r <- fresh "ok"
  emit (r <> " = call i64 " <> call)
  miss <- fresh "miss"
  emit (miss <> " = icmp eq i64 " <> r <> ", 0")
  branchIf "helper" miss slow
  poolConstant fe d unitIx

-- | The call that builds a partial application of the closure @f@ with up
-- to four more arguments (given as unboxed and boxed halves).
-- | A partial application of a known function (@Name (Env f)@, or a
-- @Let@ whose binding applies @f@ to fewer arguments than it takes),
-- built in place. The function's closure in the pool (index @pix@) is a
-- @PAp@ with nothing captured; the new one is a copy of its words with
-- two new arrays holding the @n@ values from the slots @srcs@, laid out
-- as the interpreter's @augSeg@ lays them (the last argument at index
-- 0; see "Partial applications" in jit_rt.c). The closure and its arrays
-- are one chunk, as a wide constructor's are ('genPack'). Pushes the
-- closure at @d + 1@. No limit on @n@: nothing goes through registers.
genNameInline :: FnEnv -> Int -> Int -> Deque Int -> Gen ()
genNameInline fe d pix srcs = do
  let env = feEnv fe
      ls = envLayouts env
      rts = envRts env
      layout = lPAp ls
      n = D.size srcs
      papWords = 1 + lPtrs layout + lNptrs layout
      cardWords = (n + (1 `shiftL` rCardBits rts) - 1) `shiftR` rCardBits rts
      cardWords' = (cardWords + 7) `div` 8
      bytesWords = rBytesHeader rts + n
      ptrsWords = rPtrsHeader rts + n + cardWords'
      ubytes = papWords
      bptrs = ubytes + bytesWords
      -- payload word i of the closure, as a word index from its header
      field i = lFieldOffset layout i `div` 8
  -- the values, before the allocation so nothing is held across it
  vals <- loadSources srcs
  tmpl <- poolValue pix
  ti <- fresh "pap.i"
  emit (ti <> " = ptrtoint ptr " <> tmpl <> " to i64")
  tb <- fresh "pap.base"
  emit (tb <> " = and i64 " <> ti <> ", -8")
  tp <- fresh "pap.p"
  emit (tp <> " = inttoptr i64 " <> tb <> " to ptr")
  obj <- allocWords env (papWords + bytesWords + ptrsWords)
  let word i = do
        a <- fresh "w"
        emit (a <> " = getelementptr i64, ptr " <> obj <> ", i64 " <> tshow i)
        pure a
      storeAt i what = word i >>= \a -> emit ("store " <> what <> ", ptr " <> a)
  -- the closure: the template's words (the header, the reference, the
  -- entry, its empty arrays, and the combinator's numbers)...
  forM_ [0 .. papWords - 1] $ \i -> do
    sa <- fresh "t.a"
    emit (sa <> " = getelementptr i64, ptr " <> tp <> ", i64 " <> tshow i)
    v <- fresh "t"
    emit (v <> " = load i64, ptr " <> sa)
    storeAt i ("i64 " <> v)
  -- ...then the ByteArray# and the Array# after it, the fields in reverse
  storeAt ubytes ("i64 " <> tshow (rArrWordsInfo rts))
  storeAt (ubytes + rBytesCount rts) ("i64 " <> tshow (8 * n))
  storeAt bptrs ("i64 " <> tshow (rArrPtrsInfo rts))
  storeAt (bptrs + rPtrsCount rts) ("i64 " <> tshow n)
  storeAt (bptrs + rPtrsSize rts) ("i64 " <> tshow (n + cardWords'))
  forM_ [0 .. cardWords' - 1] $ \c -> storeAt (bptrs + rPtrsHeader rts + n + c) "i64 0"
  iforM_ vals $ \j (Pair u b) -> do
    storeAt (ubytes + rBytesHeader rts + (n - 1 - j)) ("i64 " <> u)
    storeAt (bptrs + rPtrsHeader rts + (n - 1 - j)) ("ptr " <> b)
  -- the closure's two array fields point at them
  ua <- word ubytes
  storeAt (field 2) ("ptr " <> ua)
  ba <- word bptrs
  storeAt (field 3) ("ptr " <> ba)
  oi <- fresh "pap"
  emit (oi <> " = ptrtoint ptr " <> obj <> " to i64")
  tg <- fresh "pap.tagged"
  emit (tg <> " = or i64 " <> oi <> ", " <> tshow (lPtrTag layout))
  tgp <- fresh "pap"
  emit (tgp <> " = inttoptr i64 " <> tg <> " to ptr")
  storeU (d + 1) "-1"
  storeB (d + 1) tgp

-- | A partial application of a function value found on the stack (@Name
-- (Stk i)@, the closure in register @f@): the C helper copies it with the
-- values added, since how much it already holds is only known when it
-- runs. The values go to the helper on the Unison stack, in the slots
-- above the depth, which are scratch here as they are for a call's
-- arguments and which the entry check covers. Null from the helper (not
-- a @PAp@) takes @slow@.
genNameStack :: FnEnv -> Int -> Text -> Text -> Deque Int -> Gen ()
genNameStack fe d slow f srcs = do
  let n = D.size srcs
  vals <- loadSources srcs
  iforM_ vals $ \j (Pair u b) -> do
    ua <- stackAddrU (d + 1 + j)
    emit ("store i64 " <> u <> ", ptr " <> ua)
    ba <- stackAddrB (d + 1 + j)
    pushOld fe [ba]
    emit ("store ptr " <> b <> ", ptr " <> ba)
  base <- fpPlus (d + 1)
  top <- fpPlus (d + n)
  markWritten (feEnv fe) top
  listHelper d slow ("@unison_jit_name(ptr %ctx, ptr " <> f <> ", i64 " <> tshow n <> ", i64 " <> base <> ")")

-- | Calls a list helper that returns a boxed result, or null for a case
-- it leaves to the interpreter (@slow@); pushes the result.
listHelper :: Int -> Text -> Text -> Gen ()
listHelper d slow call = do
  r <- fresh "list"
  emit (r <> " = call ptr " <> call)
  miss <- fresh "miss"
  emit (miss <> " = icmp eq ptr " <> r <> ", null")
  branchIf "list" miss slow
  storeU (d + 1) "-1"
  storeB (d + 1) r

-- | A pool entry, loaded.
poolValue :: Int -> Gen Text
poolValue ix = do
  usePool ix
  a <- fresh "pool.a"
  emit (a <> " = getelementptr ptr, ptr %pool, i64 " <> tshow ix)
  v <- fresh "const"
  emit (v <> " = load ptr, ptr " <> a)
  pure v

-- | Records that the function uses this pool index.
usePool :: Int -> Gen ()
usePool ix = modify' (\s -> s {gsMaxPool = max (gsMaxPool s) ix})

-- | Pushes a pool entry as a boxed value.
poolConstant :: FnEnv -> Int -> Int -> Gen ()
poolConstant _fe d ix = do
  usePool ix
  a <- fresh "pool.a"
  emit (a <> " = getelementptr ptr, ptr %pool, i64 " <> tshow ix)
  v <- fresh "const"
  emit (v <> " = load ptr, ptr " <> a)
  storeU (d + 1) "-1"
  storeB (d + 1) v

-- | Stores an unboxed result with its type tag at depth @d + 1@.
result :: FnEnv -> Int -> Text -> Text -> Gen ()
result _fe d tag v = storeU (d + 1) v >> storeB (d + 1) tag

-- | Stores a boolean result: a boxed enumeration closure.
resultBool :: FnEnv -> Int -> Text -> Gen ()
resultBool _fe d c = setBoolKind (d + 1) c

binop :: Text -> Text -> Text -> Gen Text
binop op x y = do
  r <- fresh "r"
  emit (r <> " = " <> op <> " i64 " <> x <> ", " <> y)
  pure r

cmp :: Text -> Text -> Text -> Gen Text
cmp op x y = do
  r <- fresh "c"
  emit (r <> " = icmp " <> op <> " i64 " <> x <> ", " <> y)
  pure r

-- | Branches to a resume exit if the condition holds, else continues.
exitIf :: FnEnv -> Int -> MSection -> Text -> Gen ()
exitIf fe d sect c = do
  slow <- exitBlock fe d (Resume (feCix fe) sect)
  ok <- freshLabel "ok"
  emit ("br i1 " <> c <> ", label %" <> slow <> ", label %" <> ok <> unlikely)
  startBlock ok

genPrim1 :: FnEnv -> Int -> Prim1 -> Text -> MSection -> Gen ()
genPrim1 fe d op x _sect = case op of
  DECI -> binop "sub" x "1" >>= int
  DECN -> binop "sub" x "1" >>= nat
  INCI -> binop "add" x "1" >>= int
  INCN -> binop "add" x "1" >>= nat
  NEGI -> binop "sub" "0" x >>= int
  COMN -> binop "xor" x "-1" >>= nat
  COMI -> binop "xor" x "-1" >>= int
  TRNC -> do
    neg <- cmp "slt" x "0"
    r <- fresh "r"
    emit (r <> " = select i1 " <> neg <> ", i64 0, i64 " <> x)
    nat r
  LZRO -> count "ctlz" ", i1 false"
  TZRO -> count "cttz" ", i1 false"
  POPC -> count "ctpop" ""
  SGNI -> do
    neg <- cmp "slt" x "0"
    pos <- cmp "sgt" x "0"
    a <- fresh "r"
    emit (a <> " = select i1 " <> pos <> ", i64 1, i64 0")
    r <- fresh "r"
    emit (r <> " = select i1 " <> neg <> ", i64 -1, i64 " <> a)
    int r
  -- Floats. A Float is its IEEE bits in the unboxed slot. These match the
  -- interpreter's Haskell operation for operation (Machine/Primops.hs):
  -- compiled Haskell calls libm for exp, log, the trigonometric and
  -- hyperbolic functions, uses an instruction for sqrt and abs, and converts
  -- to Int with a saturating conversion (fcvtzs on arm64; NaN gives 0),
  -- which is what the saturating intrinsic lowers to. `round` is rint
  -- (half to even) then that conversion. `ceiling` and `floor` are
  -- GHC.Float's ceilingDoubleInt and floorDoubleInt: truncate, then add or
  -- subtract one (wrapping) if the remainder x - n has the right sign, which
  -- is not what a saturating ceil would give out of range, so it is done
  -- the same way here.
  ITOF -> do
    r <- fresh "f"
    emit (r <> " = sitofp i64 " <> x <> " to double")
    flt r
  NTOF -> do
    r <- fresh "f"
    emit (r <> " = uitofp i64 " <> x <> " to double")
    flt r
  ABSF -> toF x >>= call1 "llvm.fabs.f64" >>= flt
  SQRT -> toF x >>= call1 "llvm.sqrt.f64" >>= flt
  EXPF -> toF x >>= call1 "exp" >>= flt
  LOGF -> toF x >>= call1 "log" >>= flt
  COSF -> toF x >>= call1 "cos" >>= flt
  SINF -> toF x >>= call1 "sin" >>= flt
  TANF -> toF x >>= call1 "tan" >>= flt
  COSH -> toF x >>= call1 "cosh" >>= flt
  SINH -> toF x >>= call1 "sinh" >>= flt
  TANH -> toF x >>= call1 "tanh" >>= flt
  ACOS -> toF x >>= call1 "acos" >>= flt
  ASIN -> toF x >>= call1 "asin" >>= flt
  ATAN -> toF x >>= call1 "atan" >>= flt
  ASNH -> toF x >>= call1 "asinh" >>= flt
  ACSH -> toF x >>= call1 "acosh" >>= flt
  ATNH -> toF x >>= call1 "atanh" >>= flt
  CEIL -> ceilFloor "ogt" "add"
  FLOR -> ceilFloor "olt" "sub"
  RNDF -> toF x >>= call1 "llvm.rint.f64" >>= toInt >>= int
  TRNF -> toF x >>= toInt >>= int
  _ -> error "genPrim1: unsupported"
  where
    int = result fe d (feTagInt fe)
    nat = result fe d (feTagNat fe)
    flt f = ofF f >>= result fe d (feTagFloat fe)
    count name flag = do
      r <- fresh "r"
      emit (r <> " = call i64 @llvm." <> name <> ".i64(i64 " <> x <> flag <> ")")
      nat r
    call1 name f = do
      r <- fresh "f"
      emit (r <> " = call double @" <> name <> "(double " <> f <> ")")
      pure r
    toInt f = do
      r <- fresh "r"
      emit (r <> " = call i64 @llvm.fptosi.sat.i64.f64(double " <> f <> ")")
      pure r
    -- n = truncate x; r = x - n; if r `pred` 0 then n `op` 1 else n
    ceilFloor pred op = do
      f <- toF x
      n <- toInt f
      back <- fresh "f"
      emit (back <> " = sitofp i64 " <> n <> " to double")
      rem <- fresh "f"
      emit (rem <> " = fsub double " <> f <> ", " <> back)
      c <- fresh "c"
      emit (c <> " = fcmp " <> pred <> " double " <> rem <> ", 0.0")
      n1 <- binop op n "1"
      r <- fresh "r"
      emit (r <> " = select i1 " <> c <> ", i64 " <> n1 <> ", i64 " <> n)
      int r

-- | An unboxed slot's bits as a double, and back.
toF, ofF :: Text -> Gen Text
toF x = do
  f <- fresh "f"
  emit (f <> " = bitcast i64 " <> x <> " to double")
  pure f
ofF f = do
  r <- fresh "bits"
  emit (r <> " = bitcast double " <> f <> " to i64")
  pure r

genPrim2 :: FnEnv -> Int -> Prim2 -> Text -> Text -> MSection -> Gen ()
genPrim2 fe d op x y sect = case op of
  ADDN -> binop "add" x y >>= nat
  SUBN -> binop "sub" x y >>= int -- Nat.sub gives an Int
  MULN -> binop "mul" x y >>= nat
  ANDN -> binop "and" x y >>= nat
  IORN -> binop "or" x y >>= nat
  XORN -> binop "xor" x y >>= nat
  DRPN -> do
    -- if n >= m then 0 else m - n
    c <- cmp "uge" y x
    s <- binop "sub" x y
    r <- fresh "r"
    emit (r <> " = select i1 " <> c <> ", i64 0, i64 " <> s)
    nat r
  DIVN -> divZero >> binop "udiv" x y >>= nat
  MODN -> divZero >> binop "urem" x y >>= nat
  ADDI -> binop "add" x y >>= int
  SUBI -> binop "sub" x y >>= int
  MULI -> binop "mul" x y >>= int
  ANDI -> binop "and" x y >>= int
  IORI -> binop "or" x y >>= int
  XORI -> binop "xor" x y >>= int
  DIVI -> do
    divZero
    divOverflow
    -- Haskell's div rounds toward negative infinity
    q <- binop "sdiv" x y
    r <- binop "srem" x y
    nz <- cmp "ne" r "0"
    signs <- binop "xor" r y
    neg <- cmp "slt" signs "0"
    adjust <- fresh "adj"
    emit (adjust <> " = and i1 " <> nz <> ", " <> neg)
    q1 <- binop "sub" q "1"
    res <- fresh "r"
    emit (res <> " = select i1 " <> adjust <> ", i64 " <> q1 <> ", i64 " <> q)
    int res
  MODI -> do
    divZero
    divOverflow
    r <- binop "srem" x y
    nz <- cmp "ne" r "0"
    signs <- binop "xor" r y
    neg <- cmp "slt" signs "0"
    adjust <- fresh "adj"
    emit (adjust <> " = and i1 " <> nz <> ", " <> neg)
    r1 <- binop "add" r y
    res <- fresh "r"
    emit (res <> " = select i1 " <> adjust <> ", i64 " <> r1 <> ", i64 " <> r)
    int res
  EQLN -> cmp "eq" x y >>= bool
  NEQN -> cmp "ne" x y >>= bool
  LEQN -> cmp "ule" x y >>= bool
  LESN -> cmp "ult" x y >>= bool
  EQLI -> cmp "eq" x y >>= bool
  NEQI -> cmp "ne" x y >>= bool
  LEQI -> cmp "sle" x y >>= bool
  LESI -> cmp "slt" x y >>= bool
  SHLN -> shift "shl" "0" >>= nat
  SHRN -> shift "lshr" "0" >>= nat
  SHLI -> shift "shl" "0" >>= int
  SHRI -> do
    -- an arithmetic shift by 64 or more gives the sign
    sign <- fresh "sign"
    emit (sign <> " = ashr i64 " <> x <> ", 63")
    shift "ashr" sign >>= int
  -- Haskell's ^ by squaring; the same result modulo 2^64 whatever the order
  -- of the multiplications, so a C loop is exact.
  POWI -> callPow >>= int
  POWN -> callPow >>= nat
  -- a value with another type tag (the tag's number is the second argument,
  -- a literal in the builtins that use this)
  CAST -> do
    isChar <- cmp "eq" y "0"
    isFloat <- cmp "eq" y "1"
    isInt <- cmp "eq" y "2"
    t0 <- fresh "tag"
    emit (t0 <> " = select i1 " <> isInt <> ", ptr " <> feTagInt fe <> ", ptr " <> feTagNat fe)
    t1 <- fresh "tag"
    emit (t1 <> " = select i1 " <> isFloat <> ", ptr " <> feTagFloat fe <> ", ptr " <> t0)
    t2 <- fresh "tag"
    emit (t2 <> " = select i1 " <> isChar <> ", ptr " <> feTagChar fe <> ", ptr " <> t1)
    result fe d t2 x
  -- Floats (see genPrim1 for the conventions)
  ADDF -> fbin "fadd" >>= flt
  SUBF -> fbin "fsub" >>= flt
  MULF -> fbin "fmul" >>= flt
  DIVF -> fbin "fdiv" >>= flt
  -- Haskell's == and /= on Double are the ordered and unordered IEEE tests
  EQLF -> fcmp "oeq" >>= bool
  NEQF -> fcmp "une" >>= bool
  LEQF -> fcmp "ole" >>= bool
  LESF -> fcmp "olt" >>= bool
  -- Ord Double's defaults: max x y = if x <= y then y else x, min likewise
  MAXF -> do
    Pair fx fy <- floats
    c <- fcmpOn "ole" fx fy
    r <- fresh "f"
    emit (r <> " = select i1 " <> c <> ", double " <> fy <> ", double " <> fx)
    flt r
  MINF -> do
    Pair fx fy <- floats
    c <- fcmpOn "ole" fx fy
    r <- fresh "f"
    emit (r <> " = select i1 " <> c <> ", double " <> fx <> ", double " <> fy)
    flt r
  POWF -> do
    Pair fx fy <- floats
    r <- fresh "f"
    emit (r <> " = call double @pow(double " <> fx <> ", double " <> fy <> ")")
    flt r
  -- logBase x y = log y / log x
  LOGB -> do
    Pair fx fy <- floats
    ly <- fresh "f"
    emit (ly <> " = call double @log(double " <> fy <> ")")
    lx <- fresh "f"
    emit (lx <> " = call double @log(double " <> fx <> ")")
    r <- fresh "f"
    emit (r <> " = fdiv double " <> ly <> ", " <> lx)
    flt r
  -- GHC's atan2 is defined by cases in Haskell, not libm's; the C helper is a port
  ATN2 -> do
    Pair fx fy <- floats
    r <- fresh "f"
    emit (r <> " = call double @unison_jit_atan2(double " <> fx <> ", double " <> fy <> ")")
    flt r
  _ -> error "genPrim2: unsupported"
  where
    int = result fe d (feTagInt fe)
    nat = result fe d (feTagNat fe)
    bool = resultBool fe d
    flt f = ofF f >>= result fe d (feTagFloat fe)
    floats = Pair <$> toF x <*> toF y
    fbin instr = do
      Pair fx fy <- floats
      r <- fresh "f"
      emit (r <> " = " <> instr <> " double " <> fx <> ", " <> fy)
      pure r
    fcmpOn pred fx fy = do
      c <- fresh "c"
      emit (c <> " = fcmp " <> pred <> " double " <> fx <> ", " <> fy)
      pure c
    fcmp pred = floats >>= \(Pair fx fy) -> fcmpOn pred fx fy
    callPow = do
      r <- fresh "r"
      emit (r <> " = call i64 @unison_jit_pow(i64 " <> x <> ", i64 " <> y <> ")")
      pure r
    divZero = cmp "eq" y "0" >>= exitIf fe d sect
    divOverflow = cmp "eq" y "-1" >>= exitIf fe d sect
    -- Haskell rejects negative shifts and gives `big` for shifts of 64 or more
    shift instr big = do
      neg <- cmp "slt" y "0"
      exitIf fe d sect neg
      wide <- cmp "sge" y "64"
      s <- binop instr x y
      r <- fresh "r"
      emit (r <> " = select i1 " <> wide <> ", i64 " <> big <> ", i64 " <> s)
      pure r

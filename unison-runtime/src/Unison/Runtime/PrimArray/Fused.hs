-- | Fused loops for compiled lambdas: under the JIT, a compiled lambda's
-- plan (Unison.Runtime.PrimArray.Lambda) becomes one loop over the
-- elements, each element through every step, which LLVM vectorizes for the
-- host CPU; without it, the plan runs in blocks (cbits/numeric/plan.c).
--
-- This module is the meeting point: the JIT registers how it compiles a
-- module ('setCompiler', once LLVM is loaded), and the operations look up
-- a plan's loop by its shape ('fusedLoop'), asking for it on first sight.
-- A loop is shared by every plan of the same shape: the numbers in a plan
-- (literals and captured values) are the loop's arguments, not part of it.
-- Until a loop is ready (it compiles on the JIT's compile thread under
-- @on@, at once under @eager@) the blocks run.
--
-- A loop LLVM refuses is a mistake in the code that wrote it, and the
-- blocks give the same answers many times slower, so nothing but a
-- timing would show it: the next use of any loop fails with LLVM's
-- message instead ('refusal'). @UNISON_LOOP_REFUSED=ignore@ runs the
-- blocks for that shape, as before 2026-12-02.
module Unison.Runtime.PrimArray.Fused
  ( Outcome (..),
    Compile,
    setCompiler,
    fusedLoop,
    fusedReady,
    fusedPending,
    fusedAvailable,
  )
where

import Control.Exception (throwIO)
import Control.Monad (unless)
import Data.IORef
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Foreign.Ptr (FunPtr)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | What became of a request to compile a loop.
data Outcome
  = -- | compiled: the loop's address
    Compiled (FunPtr ())
  | -- | LLVM refused it, and why: every later use of a loop fails with
    -- this (under @UNISON_LOOP_REFUSED=ignore@ the blocks run for this
    -- shape from now on)
    Refused String
  | -- | not taken (the compile thread's queue was full): asked again next time
    Dropped

-- | How the JIT compiles a loop: its IR (the loop's function; the JIT adds
-- the operations it calls, cbits/numeric/ops.ll), its symbol, and what to
-- do with the outcome, which may be called later, from another thread.
type Compile = Text -> String -> (Outcome -> IO ()) -> IO ()

data Entry = Pending | Ready !(FunPtr ()) | Failed

compiler :: IORef (Maybe Compile)
compiler = unsafePerformIO (newIORef Nothing)
{-# NOINLINE compiler #-}

loops :: IORef (Map.Map [Int64] Entry)
loops = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE loops #-}

counter :: IORef Int
counter = unsafePerformIO (newIORef 0)
{-# NOINLINE counter #-}

-- | The first loop LLVM refused, and why.
refusal :: IORef (Maybe String)
refusal = unsafePerformIO (newIORef Nothing)
{-# NOINLINE refusal #-}

ignoreRefused :: Bool
ignoreRefused = unsafePerformIO ((== Just "ignore") <$> lookupEnv "UNISON_LOOP_REFUSED")
{-# NOINLINE ignoreRefused #-}

-- | Fails if a loop was refused.
checkRefused :: IO ()
checkRefused =
  readIORef refusal >>= \case
    Nothing -> pure ()
    Just e ->
      throwIO . userError $
        "A generated loop did not compile (a bug in the runtime; UNISON_LOOP_REFUSED=ignore runs without it, slower): " ++ e

-- | Whether the JIT can compile loops.
fusedAvailable :: IO Bool
fusedAvailable = (\case Just _ -> True; Nothing -> False) <$> readIORef compiler

-- | Called by the JIT once it can compile.
setCompiler :: Compile -> IO ()
setCompiler c = writeIORef compiler (Just c)

-- | The loop for a shape, if it is compiled already (and so was asked for
-- before).
fusedReady :: [Int64] -> IO (Maybe (FunPtr ()))
fusedReady key = do
  checkRefused
  readIORef loops >>= \m -> pure case Map.lookup key m of
    Just (Ready f) -> Just f
    _ -> Nothing

-- | Whether a loop has been asked for and isn't compiled yet.
fusedPending :: [Int64] -> IO Bool
fusedPending key =
  readIORef loops >>= \m -> pure case Map.lookup key m of
    Just Pending -> True
    _ -> False

-- | The loop for a plan's shape, if it is compiled. On first sight of a
-- shape, and when the JIT can compile, asks for it: @ir sym@ is the loop's
-- IR, defining @sym@. Under @eager@ the loop is ready by the time this
-- returns.
fusedLoop :: [Int64] -> (String -> Text) -> IO (Maybe (FunPtr ()))
fusedLoop key ir = do
  checkRefused
  fusedLoop' key ir

fusedLoop' :: [Int64] -> (String -> Text) -> IO (Maybe (FunPtr ()))
fusedLoop' key ir =
  (Map.lookup key <$> readIORef loops) >>= \case
    Just (Ready f) -> pure (Just f)
    Just _ -> pure Nothing
    Nothing ->
      readIORef compiler >>= \case
        Nothing -> pure Nothing
        Just compile -> do
          claimed <- atomicModifyIORef' loops $ \m ->
            if Map.member key m then (m, False) else (Map.insert key Pending m, True)
          if not claimed
            then pure Nothing
            else do
              n <- atomicModifyIORef' counter (\i -> (i + 1, i))
              let sym = "unison_fused_" ++ show n
                  done = \case
                    Compiled f -> set (Ready f)
                    Refused e -> do
                      unless ignoreRefused (atomicModifyIORef' refusal (\r -> (maybe (Just (sym ++ ": " ++ e)) Just r, ())))
                      set Failed
                    Dropped -> atomicModifyIORef' loops (\m -> (Map.delete key m, ()))
                  set e = atomicModifyIORef' loops (\m -> (Map.insert key e m, ()))
              compile (ir sym) sym done
              checkRefused
              (Map.lookup key <$> readIORef loops) >>= \case
                Just (Ready f) -> pure (Just f)
                _ -> pure Nothing

{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | A check of values, for finding a malformed closure (debugging; see
-- unison-src/transcripts-manual/jit-loops-crash.md). With LOOP_VERIFY set,
-- the loop builders check what they are given, then collect, so that a bad
-- object shows up where it arrives, not at some later collection.
--
-- The check walks a value to a bounded depth, never into code: every
-- pointer in a strict field must be tagged (native code must not store an
-- untagged one there; GHC's code reads such a field without entering it),
-- every closure reached must be a constructor, and a partial
-- application's unboxed and boxed captures must agree in number.
module Unison.Runtime.Loop.Verify
  ( verifyEnabled,
    verifyVal,
    verifyStack,
  )
where

import Control.Monad (forM_, unless, when)
import Data.Primitive.Array (indexArrayM, readArray, sizeofArray, sizeofMutableArray)
import Data.Primitive.ByteArray (sizeofByteArray)
import GHC.Exts (Addr#, State#, RealWorld, Word (W#), addr2Int#, and#, anyToAddr#, int2Word#)
import GHC.Exts.Heap qualified as H
import GHC.IO (IO (..))
import GHC.InfoProv (whereFrom)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import Unison.Runtime.Stack

verifyEnabled :: Bool
verifyEnabled = unsafePerformIO ((/= Nothing) <$> lookupEnv "LOOP_VERIFY")
{-# NOINLINE verifyEnabled #-}

-- | The pointer's tag bits (as it is stored, not entered).
ptrTag :: a -> IO Word
ptrTag x = IO \s -> case anyToAddr# x s of
  (# s', a #) -> (# s', W# (and# (int2Word# (addr2Int# a)) 7##) #)

_unusedAddr :: Addr# -> State# RealWorld -> State# RealWorld
_unusedAddr _ s = s

describeBox :: H.Box -> IO String
describeBox (H.Box x) = describe x

-- | The kind of a heap object, and its constructor when it is one.
describe :: a -> IO String
describe x = do
  i <- H.getClosureData x
  pure case i of
    H.ConstrClosure {H.pkg = pk, H.modl = m, H.name = n} -> pk ++ ":" ++ m ++ "." ++ n
    other -> show (H.tipe (H.info other))

-- | Checks a value, saying where it came from; reports and stops at the
-- first fault.
verifyVal :: String -> Val -> IO ()
verifyVal path v = goVal (3 :: Int) path v
  where
    bad p msg = do
      hPutStrLn stderr ("[verify] " ++ p ++ ": " ++ msg)
      error ("loop verify: " ++ p ++ ": " ++ msg)
    goVal d p (Val _ b) = do
      t <- ptrTag b
      when (t == 0) $ bad p "untagged pointer in a Val's boxed field"
      goClo d p b
    goClo d p c = do
      info <- H.getClosureData c
      case info of
        H.ConstrClosure {} -> pure ()
        other -> do
          -- what the thunk holds, and what it evaluates to
          fvs <- mapM describeBox (H.ptrArgs other)
          origin <- whereFrom c
          hPutStrLn stderr ("[verify] " ++ p ++ ": made by " ++ show origin)
          hPutStrLn stderr ("[verify] " ++ p ++ ": free variables: " ++ show fvs ++ ", data words: " ++ show (H.dataArgs other))
          forced <- case c of Closure g -> g `seq` describe c
          bad p ("not a constructor: " ++ take 200 (show (H.tipe (H.info other))) ++ "; forced, it is " ++ forced)
      when (d > 0) $ case c of
        Closure g -> case g of
          GData1 _ a -> goVal (d - 1) (p ++ ".1") a
          GData2 _ a b' -> goVal (d - 1) (p ++ ".1") a >> goVal (d - 1) (p ++ ".2") b'
          GData3 _ a b' c' -> mapM_ (\(i, x) -> goVal (d - 1) (p ++ "." ++ show i) x) (zip [1 :: Int ..] [a, b', c'])
          GData4 _ a b' c' e -> mapM_ (\(i, x) -> goVal (d - 1) (p ++ "." ++ show i) x) (zip [1 :: Int ..] [a, b', c', e])
          GData5 _ a b' c' e f -> mapM_ (\(i, x) -> goVal (d - 1) (p ++ "." ++ show i) x) (zip [1 :: Int ..] [a, b', c', e, f])
          GData6 _ a b' c' e f h -> mapM_ (\(i, x) -> goVal (d - 1) (p ++ "." ++ show i) x) (zip [1 :: Int ..] [a, b', c', e, f, h])
          GDataG _ u bs -> segs d (p ++ ".G") u bs
          GPAp cix _ u bs -> segs d (p ++ ".pap(" ++ show cix ++ ")") u bs
          GCaptured _ _ u bs -> segs d (p ++ ".cont") u bs
          _ -> pure ()
    segs d p u bs = do
      let n = sizeofArray bs
      unless (sizeofByteArray u == 8 * n) $
        bad p ("captures disagree: " ++ show (sizeofByteArray u) ++ " unboxed bytes, " ++ show n ++ " boxed")
      forM_ [0 .. n - 1] \i -> do
        -- strictly: a lazy index would be a thunk of the verifier's own
        c <- indexArrayM bs i
        goClo (d - 1) (p ++ "[" ++ show i ++ "]") c

-- | Every element of the boxed stack must be a closure GHC can scan (the
-- collector reads the whole array): reports the first that isn't.
verifyStack :: String -> Stack -> IO ()
verifyStack where_ (Stack _ _ sp _ bstk) = do
  let n = sizeofMutableArray bstk
  forM_ [0 .. n - 1] \i -> do
    c <- readArray bstk i
    info <- H.getClosureData c
    case info of
      H.ConstrClosure {} -> pure ()
      other -> do
        let msg = "stack slot " ++ show i ++ " (sp " ++ show sp ++ ") at " ++ where_ ++ ": " ++ show (H.tipe (H.info other))
        hPutStrLn stderr ("[verify] " ++ msg)
        error ("loop verify: " ++ msg)

{-# LANGUAGE ForeignFunctionInterface #-}

-- | Bytes outside the heap, as a @PinnedByteArray@: a memory-mapped file
-- (@IO.mmap.read@, @IO.mmap.write@, @IO.mmap.create@) or memory from C
-- (@PinnedByteArray.fromForeignPtr@)
-- (unison-runtime/src/Unison/Runtime/PrimitiveArray/README.md).
--
-- A @PinnedByteArray@ is one of two things at run time ('Pinned'): a
-- pinned heap byte array, as it always was, or a 'Borrowed', which is an
-- address, a size, and the 'ForeignPtr' that keeps the bytes valid (for a
-- mapping, its finalizer unmaps it; cbits/mmap.c). Everything that takes
-- a @PinnedByteArray@ works from its address and size, and so takes
-- either; @PinnedByteArray.cast@, which gives the same object as a
-- @MutableByteArray@, can't give a 'Borrowed' one and raises.
module Unison.Runtime.Borrowed
  ( Borrowed (..),
    Pinned (..),
    MapMode (..),
    mapFile,
    flushBorrowed,
    fromForeignPtr,
    pinnedSize,
    withPinnedPtr,
  )
where

import Control.Monad.Primitive (RealWorld)
import Data.Int (Int64)
import Data.Primitive.ByteArray (MutableByteArray, getSizeofMutableByteArray, withMutableByteArrayContents)
import Data.Word (Word8)
import Foreign.C.String (CString)
import Foreign.ForeignPtr (ForeignPtr, castForeignPtr, newForeignPtr, withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (FunPtr, Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import GHC.Foreign qualified as GHC
import GHC.IO.Encoding (utf8)

-- | Bytes outside the heap: @bSize@ bytes at @bAddr@, valid while
-- @bKeep@ is alive. @bMapped@ for a memory-mapped file, whose @bKeep@
-- points to its mapping.
data Borrowed = Borrowed
  { bAddr :: !(Ptr Word8),
    bSize :: !Int,
    bKeep :: !(ForeignPtr ()),
    bMapped :: !Bool
  }

-- | A @PinnedByteArray@: a pinned heap byte array, or bytes outside the
-- heap.
data Pinned
  = PinnedHeap !(MutableByteArray RealWorld)
  | PinnedOut !Borrowed

-- | How a file is mapped: privately for reading (writes stay in the
-- process), shared for writing, or shared after the file is created (or
-- truncated or extended) to a size.
data MapMode = MapRead | MapWrite | MapCreate !Int

data CMap

foreign import ccall safe "unison_mmap_open"
  c_mmap_open :: CString -> Int64 -> Int64 -> Ptr Int64 -> IO (Ptr CMap)

foreign import ccall unsafe "&unison_mmap_close"
  p_mmap_close :: FunPtr (Ptr CMap -> IO ())

foreign import ccall safe "unison_mmap_flush"
  c_mmap_flush :: Ptr CMap -> IO Int64

foreign import ccall unsafe "unison_mmap_addr"
  c_mmap_addr :: Ptr CMap -> IO (Ptr Word8)

foreign import ccall unsafe "unison_mmap_size"
  c_mmap_size :: Ptr CMap -> IO Int64

foreign import ccall unsafe "unison_mmap_error"
  c_mmap_error :: Int64 -> CString -> Int64 -> IO ()

-- | The whole file at the path, mapped; an 'IOError' if it can't be.
mapFile :: String -> MapMode -> IO Borrowed
mapFile path mode = do
  let (code, size) = case mode of
        MapRead -> (0, 0)
        MapWrite -> (1, 0)
        MapCreate n -> (2, fromIntegral n)
  m <- GHC.withCString utf8 path \cpath -> alloca \err -> do
    m <- c_mmap_open cpath code size err
    if m == nullPtr
      then peek err >>= systemError
      else pure m
  keep <- newForeignPtr p_mmap_close m
  addr <- c_mmap_addr m
  n <- c_mmap_size m
  pure (Borrowed addr (fromIntegral n) (castForeignPtr keep) True)
  where
    systemError e = do
      msg <- errorText e
      ioError (userError (path ++ ": " ++ msg))

errorText :: Int64 -> IO String
errorText e = allocaBytes 256 \buf -> do
  c_mmap_error e buf 256
  GHC.peekCString utf8 buf

-- | Waits until writes to a mapped file's bytes have reached the file;
-- does nothing for other bytes.
flushBorrowed :: Borrowed -> IO ()
flushBorrowed b
  | bMapped b = withForeignPtr (bKeep b) \m -> do
      e <- c_mmap_flush (castPtr m)
      if e == 0 then pure () else errorText e >>= ioError . userError . ("flush: " ++)
  | otherwise = pure ()

-- | The bytes at a 'ForeignPtr', so many of them.
fromForeignPtr :: ForeignPtr a -> Int -> Borrowed
fromForeignPtr fp n = Borrowed (castPtr (unsafeForeignPtrToPtr fp)) n (castForeignPtr fp) False

pinnedSize :: Pinned -> IO Int
pinnedSize (PinnedHeap m) = getSizeofMutableByteArray m
pinnedSize (PinnedOut b) = pure (bSize b)

-- | The address of the bytes, kept valid while the action runs.
withPinnedPtr :: Pinned -> (Ptr Word8 -> IO r) -> IO r
withPinnedPtr (PinnedHeap m) f = withMutableByteArrayContents m f
withPinnedPtr (PinnedOut b) f = withForeignPtr (bKeep b) \_ -> f (bAddr b)

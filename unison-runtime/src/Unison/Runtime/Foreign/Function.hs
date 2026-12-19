{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}

module Unison.Runtime.Foreign.Function
  ( ForeignConvention (..),
    foreignCall,
    readsAtError,
    foreignConventionError,
    pseudoConstructors,
    functionReplacements,
    functionUnreplacements,
  )
where

import Control.Concurrent (ThreadId, forkIO)
import Control.Concurrent as SYS
  ( killThread,
    threadDelay,
  )
import Control.Concurrent.MVar as SYS
import Control.Concurrent.STM qualified as STM
import Control.DeepSeq (NFData)
import Control.Exception
import Control.Exception.Safe qualified as Exception
import Control.Monad.Catch (MonadCatch)
import Control.Monad.Primitive qualified as PA
import Crypto.Error (CryptoError (..), CryptoFailable (..))
import Crypto.Hash qualified as Hash
import Crypto.KDF.Argon2 qualified as Argon2
import Crypto.MAC.HMAC qualified as HMAC
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Crypto.PubKey.RSA.PKCS15 qualified as RSA
import Crypto.Random (getRandomBytes)
import Data.Bits (popCount, shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteArray qualified as BA
import Data.ByteString (hGet, hGetSome, hPut)
import Data.ByteString.Lazy qualified as L
import Data.Char (chr, digitToInt, isDigit, ord)
import Data.Default (def)
import Data.Digest.Murmur64 (asWord64, hash64)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.IP (IP)
import Data.Map.Strict qualified as Map
import Data.Map.Strict.Internal qualified as Map
import Data.PEM (PEM, pemContent, pemParseLBS)
import Data.Tagged (Tagged (..))
import Data.Text qualified as TS
import Data.Text.IO qualified as Text.IO
import Data.Text.Internal qualified as TS (Text (..))
import Data.Text.Internal.Lazy qualified as TL (Text (..))
import Data.Text.Internal.StrictBuilder qualified as TB
import Data.Text.Lazy qualified as TL
import Data.Time.Clock.POSIX (POSIXTime)
import Data.Time.Clock.POSIX as SYS
  ( getPOSIXTime,
    posixSecondsToUTCTime,
    utcTimeToPOSIXSeconds,
  )
import Data.Time.LocalTime (TimeZone (..), getTimeZone)
import Data.X509 qualified as X
import Data.X509.CertificateStore qualified as X
import Data.X509.Memory qualified as X
import Data.X509.Validation as X
import Foreign.ForeignPtr qualified as FgnPtr
import Foreign.ForeignPtr.Unsafe qualified as FgnPtr
import Foreign.Marshal.Alloc qualified as Mem
import Foreign.Ptr (castFunPtr, nullPtr, plusPtr)
import Foreign.Storable qualified as Mem
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)
import GHC.Conc qualified as STM
import GHC.Exts (Int (..), indexWord8ArrayAsWord16#, indexWord8ArrayAsWord32#, indexWord8ArrayAsWord64#, readWord8ArrayAsWord16#, readWord8ArrayAsWord32#, readWord8ArrayAsWord64#, writeWord8ArrayAsWord16#, writeWord8ArrayAsWord32#, writeWord8ArrayAsWord64#)
import GHC.Float (castDoubleToWord64, castWord64ToDouble, double2Float, float2Double)
import GHC.IO (IO (IO))
import GHC.Ptr (Ptr)
import GHC.Word (Word16 (W16#), Word32 (W32#), Word64 (W64#))
import Network.Simple.TCP as SYS
  ( HostPreference (..),
    bindSock,
    closeSock,
    connectSock,
    listenSock,
    recv,
    send,
  )
import Network.Socket (Socket)
import Network.Socket as SYS
  ( PortNumber,
    Socket,
    accept,
    recvBuf,
    sendBuf,
    socketPort,
  )
import Network.TLS as TLS hiding (HashAlgorithm (HashAlgorithm), defaultHooks)
import Network.TLS.Extra.Cipher as Cipher
import Network.UDP (UDPSocket)
import Network.UDP as UDP
  ( ClientSockAddr,
    ListenSocket,
    clientSocket,
    close,
    recv,
    recvFrom,
    send,
    sendTo,
    serverSocket,
    stop,
  )
import Numeric (showHex)
import Numeric.Natural (Natural)
import System.Clock (Clock (..), getTime, nsec, sec)
import System.Directory as SYS
  ( Permissions (..),
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesPathExist,
    emptyPermissions,
    getCurrentDirectory,
    getDirectoryContents,
    getFileSize,
    getModificationTime,
    getPermissions,
    getTemporaryDirectory,
    removeDirectoryRecursive,
    removeFile,
    renameDirectory,
    renameFile,
    setCurrentDirectory,
    setOwnerExecutable,
    setOwnerReadable,
    setOwnerSearchable,
    setOwnerWritable,
    setPermissions,
  )
import System.Environment as SYS
  ( getArgs,
    getEnv,
  )
import System.Exit as SYS (ExitCode (..))
import System.FilePath (isPathSeparator)
import System.IO (BufferMode (..), Handle, IOMode, SeekMode (..))
import System.IO as SYS
  ( IOMode (..),
    hClose,
    hGetBuf,
    hGetBufSome,
    hGetBuffering,
    hGetChar,
    hGetEcho,
    hIsEOF,
    hIsOpen,
    hIsSeekable,
    hPutBuf,
    hReady,
    hSeek,
    hSetBuffering,
    hSetEcho,
    hTell,
    openFile,
    stderr,
    stdin,
    stdout,
  )
import System.IO.Temp (createTempDirectory)
import System.Process as SYS
  ( getProcessExitCode,
    proc,
    runInteractiveProcess,
    terminateProcess,
    waitForProcess,
    withCreateProcess,
  )
import System.X509 qualified as X
import Unison.Prelude hiding (Text, some)
import Unison.Reference
import Unison.Referent (Referent, pattern Ref)
import Unison.Runtime.ANF qualified as ANF
import Unison.Runtime.ANF.MurmurHash.Untyped as ANFH
import Unison.Runtime.ANF.Rehash (checkGroupHashes)
import Unison.Runtime.ANF.Serialize qualified as ANF
import Unison.Runtime.Array qualified as PA
import Unison.Runtime.Borrowed (Borrowed (..), MapMode (..), Pinned (..), flushBorrowed, fromForeignPtr, mapFile, pinnedSize, withPinnedPtr)
import Unison.Runtime.Builtin
import Unison.Runtime.Builtin.Decls qualified as Ty
import Unison.Runtime.Crypto.P256 qualified as P256
import Unison.Runtime.Crypto.Rsa qualified as Rsa
import Unison.Runtime.Exception (die, exn)
import Unison.Runtime.FFI.DLL
import Unison.Runtime.Foreign.Callback (freeCallback)
import Unison.Runtime.Foreign.Dynamic as Dyn
import Unison.Runtime.Foreign.Function.Type
  ( ForeignFunc (..),
    foreignFuncBuiltinName,
  )
import Unison.Runtime.JIT.Config qualified as JIT
import Unison.Runtime.Loop qualified as Loop
import Unison.Runtime.Loop.Graph qualified as G
import Unison.Runtime.Loop.IR.Walk qualified as LoopIR
import Unison.Runtime.MCode
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Ops qualified as Ops
import Unison.Runtime.Referenced (Referenced, dereference)
import Unison.Runtime.Signal qualified as Signal
import Unison.Runtime.Stack hiding (Failure)
import Unison.Runtime.Stack qualified as F
import Unison.Runtime.TypeTags qualified as TT
import Unison.Symbol
import Unison.Util.Bytes qualified as Bytes
import Unison.Util.Deque qualified as Sq
import Unison.Util.RefPromise
  ( Promise,
    newPromise,
    readPromise,
    tryReadPromise,
    writePromise,
  )
import Unison.Util.Text (Text, fromLazyText, pack, toLazyText, unpack)
import Unison.Util.Text qualified as Util.Text
import Unison.Util.Text.Pattern qualified as TPat
import UnliftIO qualified

-- foreignCall is explicitly NOINLINE'd because it's a _huge_ chunk of code and negatively affects code caching.
-- Because we're not inlining it, we need a wrapper using an explicitly unboxed Stack so we don't block the
-- worker-wrapper optimizations in the main eval loop.
-- It looks dump to accept an unboxed stack and then immediately box it up, but GHC is sufficiently smart to
-- unbox all of 'foreignCallHelper' when we write it this way, but it's way less work to use the regular lifted stack
-- in its implementation.
{-# NOINLINE foreignCall #-}
foreignCall :: ForeignFunc -> Args -> XStack -> IOEXStack
foreignCall !ff !args !xstk =
  estackIOToIOX $ foreignCallHelper ff args (packXStack xstk)

{-# INLINE foreignCallHelper #-}
foreignCallHelper :: ForeignFunc -> Args -> Stack -> IO (Bool, Stack)
foreignCallHelper = \case
  IO_UDP_clientSocket_impl_v1 -> mkForeignIOF $ \(host :: Util.Text.Text, port :: Util.Text.Text) ->
    let hostStr = Util.Text.toString host
        portStr = Util.Text.toString port
     in UDP.clientSocket hostStr portStr True
  IO_UDP_UDPSocket_recv_impl_v1 -> mkForeignIOF $ \(sock :: UDPSocket) -> Bytes.fromArray <$> UDP.recv sock
  IO_UDP_UDPSocket_send_impl_v1 -> mkForeignIOF $
    \(sock :: UDPSocket, bytes :: Bytes.Bytes) ->
      UDP.send sock (Bytes.toArray bytes)
  IO_UDP_UDPSocket_close_impl_v1 -> mkForeignIOF $
    \(sock :: UDPSocket) -> UDP.close sock
  IO_UDP_ListenSocket_close_impl_v1 -> mkForeignIOF $
    \(sock :: ListenSocket) -> UDP.stop sock
  IO_UDP_UDPSocket_toText_impl_v1 -> mkForeign $
    \(sock :: UDPSocket) -> pure $ show sock
  IO_UDP_serverSocket_impl_v1 -> mkForeignIOF $
    \(ip :: Util.Text.Text, port :: Util.Text.Text) ->
      let maybeIp = readMaybe $ Util.Text.toString ip :: Maybe IP
          maybePort = readMaybe $ Util.Text.toString port :: Maybe PortNumber
       in case (maybeIp, maybePort) of
            (Nothing, _) -> fail "Invalid IP Address"
            (_, Nothing) -> fail "Invalid Port Number"
            (Just ip, Just pt) -> UDP.serverSocket (ip, pt)
  IO_UDP_ListenSocket_toText_impl_v1 -> mkForeign $
    \(sock :: ListenSocket) -> pure $ show sock
  IO_UDP_ListenSocket_recvFrom_impl_v1 ->
    mkForeignIOF $
      fmap (first Bytes.fromArray) <$> UDP.recvFrom
  IO_UDP_ClientSockAddr_toText_v1 -> mkForeign $
    \(sock :: ClientSockAddr) -> pure $ show sock
  IO_UDP_ListenSocket_sendTo_impl_v1 -> mkForeignIOF $
    \(socket :: ListenSocket, bytes :: Bytes.Bytes, addr :: ClientSockAddr) ->
      UDP.sendTo socket (Bytes.toArray bytes) addr
  IO_openFile_impl_v3 -> mkForeignIOF $ \(fnameText :: Util.Text.Text, mode :: IOMode) ->
    let fname = Util.Text.toString fnameText
     in openFile fname mode
  IO_closeFile_impl_v3 -> mkForeignIOF hClose
  IO_isFileEOF_impl_v3 -> mkForeignIOF hIsEOF
  IO_isFileOpen_impl_v3 -> mkForeignIOF hIsOpen
  IO_getEcho_impl_v1 -> mkForeignIOF hGetEcho
  IO_ready_impl_v1 -> mkForeignIOF hReady
  IO_getChar_impl_v1 -> mkForeignIOF hGetChar
  IO_isSeekable_impl_v3 -> mkForeignIOF hIsSeekable
  IO_seekHandle_impl_v3 -> mkForeignIOF $
    \(h, sm, n) -> hSeek h sm (fromIntegral (n :: Int))
  IO_handlePosition_impl_v3 ->
    -- TODO: truncating integer
    mkForeignIOF $
      \h -> fromInteger @Word64 <$> hTell h
  IO_getBuffering_impl_v3 -> mkForeignIOF hGetBuffering
  IO_setBuffering_impl_v3 ->
    mkForeignIOF $
      uncurry hSetBuffering
  IO_setEcho_impl_v1 -> mkForeignIOF $ uncurry hSetEcho
  IO_getLine_impl_v1 ->
    mkForeignIOF $
      fmap Util.Text.fromText . Text.IO.hGetLine
  IO_getBytes_impl_v3 -> mkForeignIOF $
    \(h, n) -> Bytes.fromArray <$> hGet h n
  IO_getSomeBytes_impl_v1 -> mkForeignIOF $
    \(h, n) -> Bytes.fromArray <$> hGetSome h n
  IO_putBytes_impl_v3 -> mkForeignIOF $ \(h, bs) -> do
    hPut h (Bytes.toArray bs)
  -- TODO: Use `PA.withMutableByteArrayContents` here once we have Data.Primitive v9.
  IO_fillBuf_impl_v1 -> mkForeignIOF $ \(h, arr :: Pinned, n) -> do
    sizeof <- pinnedSize arr
    r <- checkBoundsPrim "IO.fillBuf.impl.v1" sizeof n 0 . pure $ Right ()
    case r of
      Left (F.Failure _ err _) -> ioError (userError (Util.Text.unpack err))
      Right _ -> withPinnedPtr arr (\ptr -> hGetBuf h ptr (fromIntegral n))
  IO_putBuf_impl_v1 -> mkForeignIOF $ \(h, arr :: Pinned, n) -> do
    sizeof <- pinnedSize arr
    r <- checkBoundsPrim "IO.putBuf.impl.v1" sizeof n 0 . pure $ Right ()
    case r of
      Left (F.Failure _ err _) -> ioError (userError (Util.Text.unpack err))
      Right _ -> withPinnedPtr arr (\ptr -> hPutBuf h ptr (fromIntegral n))
  IO_getBufSome_impl_v1 -> mkForeignIOF $ \(h, arr :: Pinned, n) -> do
    sizeof <- pinnedSize arr
    r <- checkBoundsPrim "IO.getBufSome.impl.v1" sizeof n 0 . pure $ Right ()
    case r of
      Left (F.Failure _ err _) -> ioError (userError (Util.Text.unpack err))
      Right _ -> withPinnedPtr arr (\ptr -> hGetBufSome h ptr (fromIntegral n))
  IO_systemTime_impl_v3 -> mkForeignIOF $
    \() -> getPOSIXTime
  IO_systemTimeMicroseconds_v1 -> mkForeign $
    \() -> fmap (1e6 *) getPOSIXTime
  Clock_internals_monotonic_v1 -> mkForeignIOF $
    \() -> getTime Monotonic
  Clock_internals_realtime_v1 -> mkForeignIOF $
    \() -> getTime Realtime
  Clock_internals_processCPUTime_v1 -> mkForeignIOF $
    \() -> getTime ProcessCPUTime
  Clock_internals_threadCPUTime_v1 -> mkForeignIOF $
    \() -> getTime ThreadCPUTime
  Clock_internals_sec_v1 -> mkForeign (\n -> pure (fromIntegral $ sec n :: Word64))
  Clock_internals_nsec_v1 -> mkForeign (\n -> pure (fromIntegral $ nsec n :: Word64))
  Clock_internals_systemTimeZone_v1 ->
    mkForeign
      ( \secs -> do
          TimeZone offset summer name <- getTimeZone (posixSecondsToUTCTime (fromIntegral (secs :: Int)))
          pure (offset :: Int, summer, name)
      )
  IO_getTempDirectory_impl_v3 ->
    mkForeignIOF $
      \() -> chop <$> getTemporaryDirectory
  IO_createTempDirectory_impl_v3 -> mkForeignIOF $ \prefix -> do
    temp <- getTemporaryDirectory
    chop <$> createTempDirectory temp prefix
  IO_getCurrentDirectory_impl_v3 -> mkForeignIOF $
    \() -> getCurrentDirectory
  IO_setCurrentDirectory_impl_v3 -> mkForeignIOF setCurrentDirectory
  IO_fileExists_impl_v3 -> mkForeignIOF doesPathExist
  IO_getEnv_impl_v1 -> mkForeignIOF getEnv
  IO_getArgs_impl_v1 -> mkForeignIOF $
    \() -> fmap Util.Text.pack <$> SYS.getArgs
  IO_isDirectory_impl_v3 -> mkForeignIOF doesDirectoryExist
  IO_createDirectory_impl_v3 ->
    mkForeignIOF $
      createDirectoryIfMissing True
  IO_removeDirectory_impl_v3 -> mkForeignIOF removeDirectoryRecursive
  IO_renameDirectory_impl_v3 ->
    mkForeignIOF $
      uncurry renameDirectory
  IO_directoryContents_impl_v3 ->
    mkForeignIOF $
      (fmap Util.Text.pack <$>) . getDirectoryContents
  IO_removeFile_impl_v3 -> mkForeignIOF removeFile
  IO_renameFile_impl_v3 ->
    mkForeignIOF $
      uncurry renameFile
  IO_getFileTimestamp_impl_v3 ->
    mkForeignIOF $
      fmap utcTimeToPOSIXSeconds . getModificationTime
  IO_getFilePermissions_impl_v1 ->
    mkForeignIOF getPermissions
  IO_setFilePermissions_impl_v1 ->
    mkForeignIOF $ uncurry setPermissions
  IO_getFileSize_impl_v3 ->
    -- TODO: truncating integer
    mkForeignIOF $
      \fp -> fromInteger @Word64 <$> getFileSize fp
  IO_serverSocket_impl_v3 ->
    mkForeignIOF $
      \( mhst :: Maybe Util.Text.Text,
         port
         ) ->
          fst <$> SYS.bindSock (hostPreference mhst) port
  Socket_toText -> mkForeign $
    \(sock :: Socket) -> pure $ show sock
  Handle_toText -> mkForeign $
    \(hand :: Handle) -> pure $ show hand
  ThreadId_toText -> mkForeign $
    \(threadId :: ThreadId) -> pure $ show threadId
  IO_socketPort_impl_v3 -> mkForeignIOF $
    \(handle :: Socket) -> do
      n <- SYS.socketPort handle
      return (fromIntegral n :: Word64)
  IO_listen_impl_v3 -> mkForeignIOF $
    \sk -> SYS.listenSock sk 2048
  IO_clientSocket_impl_v3 ->
    mkForeignIOF $
      fmap fst . uncurry SYS.connectSock
  IO_closeSocket_impl_v3 -> mkForeignIOF SYS.closeSock
  IO_socketAccept_impl_v3 ->
    mkForeignIOF $
      fmap fst . SYS.accept
  IO_socketSend_impl_v3 -> mkForeignIOF $
    \(sk, bs) -> SYS.send sk (Bytes.toArray bs)
  IO_socketReceive_impl_v3 -> mkForeignIOF $
    \(hs, n) ->
      maybe mempty Bytes.fromArray <$> SYS.recv hs n
  IO_socketSendBuf_impl_v1 -> mkForeignIOF $
    \(sk, buf :: Pinned, n) -> do
      sizeof <- pinnedSize buf
      r <- checkBoundsPrim "IO.socketSendBuf.impl.v1" sizeof n 0 . pure $ Right ()
      case r of
        Left (F.Failure _ err _) -> ioError (userError (Util.Text.unpack err))
        Right _ -> withPinnedPtr buf (\ptr -> SYS.sendBuf sk ptr (fromIntegral n))
  IO_socketReceiveBuf_impl_v1 -> mkForeignIOF $
    \(sk, buf :: Pinned, n) -> do
      sizeof <- pinnedSize buf
      r <- checkBoundsPrim "IO.socketReceiveBuf.impl.v1" sizeof n 0 . pure $ Right ()
      case r of
        Left (F.Failure _ err _) -> ioError (userError (Util.Text.unpack err))
        Right _ -> withPinnedPtr buf (\ptr -> SYS.recvBuf sk ptr (fromIntegral n))
  IO_kill_impl_v3 -> mkForeignIOF killThread
  IO_delay_impl_v3 -> mkForeignIOF customDelay
  IO_stdHandle -> mkForeign $
    \case
      StdIn -> pure SYS.stdin
      StdOut -> pure SYS.stdout
      StdErr -> pure SYS.stderr
  IO_process_call -> mkForeign $
    \(exe, map Util.Text.unpack -> args) ->
      withCreateProcess (proc exe args) $ \_ _ _ p ->
        exitDecode <$> waitForProcess p
  IO_process_start -> mkForeign $ \(exe, map Util.Text.unpack -> args) -> do
    handles@(_, _, _, ph) <- runInteractiveProcess exe args Nothing Nothing
    -- Best-effort reaper for the OS-level child. Without this, if user-space
    -- code drops the ProcessHandle without calling IO.process.wait or
    -- IO.process.kill, the child becomes a zombie under the long-lived UCM/MCP
    -- host process (see #6175). waitForProcess is concurrent-safe in
    -- System.Process: a subsequent IO.process.wait from user-space serializes
    -- on the handle's MVar and returns the same exit code, so semantics for
    -- well-behaved programs are unchanged.
    _ <- forkIO $ void $ waitForProcess ph
    pure handles
  IO_process_kill -> mkForeign $ terminateProcess
  IO_process_wait -> mkForeign $
    \ph -> exitDecode <$> waitForProcess ph
  IO_process_exitCode ->
    mkForeign $
      fmap (fmap exitDecode) . getProcessExitCode
  IO_signal_available -> mkForeign $ \() ->
    pure [(pack name, signal) | (name, signal) <- Signal.available]
  IO_signal_subscribe -> mkForeignIOExn Signal.subscribe
  IO_signal_Subscription_await -> mkForeignIOExn Signal.await
  IO_signal_Subscription_close -> mkForeignIOExn Signal.close
  MVar_new -> mkForeign $
    \(c :: Val) -> newMVar c
  MVar_newEmpty_v2 -> mkForeign $
    \() -> newEmptyMVar @Val
  MVar_take_impl_v3 -> mkForeignIOF $
    \(mv :: MVar Val) -> takeMVar mv
  MVar_tryTake -> mkForeign $
    \(mv :: MVar Val) -> tryTakeMVar mv
  MVar_put_impl_v3 -> mkForeignIOF $
    \(mv :: MVar Val, x) -> putMVar mv x
  MVar_tryPut_impl_v3 -> mkForeignIOF $
    \(mv :: MVar Val, x) -> tryPutMVar mv x
  MVar_swap_impl_v3 -> mkForeignIOF $
    \(mv :: MVar Val, x) -> swapMVar mv x
  MVar_isEmpty -> mkForeign $
    \(mv :: MVar Val) -> isEmptyMVar mv
  MVar_read_impl_v3 -> mkForeignIOF $
    \(mv :: MVar Val) -> readMVar mv
  MVar_tryRead_impl_v3 -> mkForeignIOF $
    \(mv :: MVar Val) -> tryReadMVar mv
  Char_toText -> mkForeign $
    \(ch :: Char) -> pure (Util.Text.singleton ch)
  Text_repeat -> mkForeign $
    \(n :: Word64, txt :: Util.Text.Text) -> pure (Util.Text.replicate (fromIntegral n) txt)
  Text_reverse ->
    mkForeign $
      pure . Util.Text.reverse
  Text_toUppercase ->
    mkForeign $
      pure . Util.Text.toUppercase
  Text_toLowercase ->
    mkForeign $
      pure . Util.Text.toLowercase
  Text_toUtf8 ->
    mkForeign $
      pure . Util.Text.toUtf8
  Text_fromUtf8_impl_v3 ->
    mkForeign $
      pure . mapLeft (\t -> F.Failure Ty.ioFailureRef (Util.Text.pack t) unitValue) . Util.Text.fromUtf8
  Tls_ClientConfig_default -> mkForeign $
    \(hostName :: Util.Text.Text, serverId :: Bytes.Bytes) ->
      fmap
        ( \store ->
            (defaultParamsClient (Util.Text.unpack hostName) (Bytes.toArray serverId))
              { TLS.clientSupported = def {TLS.supportedCiphers = Cipher.ciphersuite_strong},
                TLS.clientShared = def {TLS.sharedCAStore = store}
              }
        )
        X.getSystemCertificateStore
  Tls_ServerConfig_default ->
    mkForeign $
      \(certs :: [X.SignedCertificate], key :: X.PrivKey) ->
        pure $
          (def :: TLS.ServerParams)
            { TLS.serverSupported = def {TLS.supportedCiphers = Cipher.ciphersuite_strong},
              TLS.serverShared = def {TLS.sharedCredentials = Credentials [(X.CertificateChain certs, key)]}
            }
  Tls_ClientConfig_certificates_set ->
    let updateClient :: X.CertificateStore -> TLS.ClientParams -> TLS.ClientParams
        updateClient certs client = client {TLS.clientShared = ((clientShared client) {TLS.sharedCAStore = certs})}
     in mkForeign $
          \(certs :: [X.SignedCertificate], params :: ClientParams) -> pure $ updateClient (X.makeCertificateStore certs) params
  Tls_ClientConfig_certificates_get ->
    mkForeign $
      \(client :: TLS.ClientParams) -> pure $ X.listCertificates $ TLS.sharedCAStore $ TLS.clientShared client
  Tls_ClientConfig_alpn_set ->
    let updateClient :: [Bytes.Bytes] -> TLS.ClientParams -> TLS.ClientParams
        updateClient protocols client =
          client
            { TLS.clientHooks =
                (TLS.clientHooks client)
                  { TLS.onSuggestALPN = pure (Just (map Bytes.toArray protocols))
                  }
            }
     in mkForeign $
          \(protocols :: [Bytes.Bytes], params :: ClientParams) -> pure $ updateClient protocols params
  Tls_ServerConfig_alpn_set ->
    let updateServer :: [Bytes.Bytes] -> TLS.ServerParams -> TLS.ServerParams
        updateServer protocols server =
          server
            { TLS.serverHooks =
                (TLS.serverHooks server)
                  { TLS.onALPNClientSuggest =
                      Just $ \clientProtocols ->
                        pure $
                          foldr
                            ( \protocol selected ->
                                if Bytes.toArray protocol `elem` clientProtocols
                                  then Bytes.toArray protocol
                                  else selected
                            )
                            ""
                            protocols
                  }
            }
     in mkForeign $
          \(protocols :: [Bytes.Bytes], params :: ServerParams) -> pure $ updateServer protocols params
  Tls_ClientConfig_validation_disableHostNameValidation ->
    let customChecks = X.defaultChecks {checkFQHN = False}
        customHooks = def {TLS.onServerCertificate = X.validate X.HashSHA256 defaultHooks customChecks}
     in mkForeign $
          \(params :: TLS.ClientParams) ->
            pure $ params {TLS.clientHooks = customHooks}
  Tls_ClientConfig_validation_disableCertificateValidation ->
    let customHooks = def {TLS.onServerCertificate = \_ _ _ _ -> pure []}
     in mkForeign $
          \(params :: TLS.ClientParams) ->
            pure $ params {TLS.clientHooks = customHooks}
  Tls_ServerConfig_certificates_set ->
    let updateServer :: X.CertificateStore -> TLS.ServerParams -> TLS.ServerParams
        updateServer certs client = client {TLS.serverShared = ((serverShared client) {TLS.sharedCAStore = certs})}
     in mkForeign $
          \(certs :: [X.SignedCertificate], params :: ServerParams) -> pure $ updateServer (X.makeCertificateStore certs) params
  Tls_ServerConfig_certificates_get ->
    mkForeign $
      \(params :: ServerParams) -> pure $ X.listCertificates $ TLS.sharedCAStore $ serverShared params
  TVar_new -> mkForeign $
    \(c :: Val) -> unsafeSTMToIO $ STM.newTVar c
  TVar_read -> mkForeign $
    \(v :: STM.TVar Val) -> unsafeSTMToIO $ STM.readTVar v
  TVar_write -> mkForeign $
    \(v :: STM.TVar Val, c :: Val) ->
      unsafeSTMToIO $ STM.writeTVar v c
  TVar_newIO -> mkForeign $
    \(c :: Val) -> STM.newTVarIO c
  TVar_readIO -> mkForeign $
    \(v :: STM.TVar Val) -> STM.readTVarIO v
  TVar_swap -> mkForeign $
    \(v, c :: Val) -> unsafeSTMToIO $ STM.swapTVar v c
  STM_retry -> mkForeign $
    \() -> unsafeSTMToIO STM.retry :: IO Val
  Promise_new -> mkForeign $
    \() -> newPromise @Val
  Promise_read -> mkForeign $
    \(p :: Promise Val) -> readPromise p
  Promise_tryRead -> mkForeign $
    \(p :: Promise Val) -> tryReadPromise p
  Promise_write -> mkForeign $
    \(p :: Promise Val, a :: Val) -> writePromise p a
  Tls_newClient_impl_v3 ->
    mkForeignTls $
      \( config :: TLS.ClientParams,
         socket :: SYS.Socket
         ) -> Tls socket <$> TLS.contextNew socket config
  Tls_newServer_impl_v3 ->
    mkForeignTls $
      \( config :: TLS.ServerParams,
         socket :: SYS.Socket
         ) -> Tls socket <$> TLS.contextNew socket config
  Tls_handshake_impl_v3 -> mkForeignTls $
    \(tls :: Tls) -> TLS.handshake tls.context
  Tls_negotiatedProtocol -> mkForeignTls $
    \(tls :: Tls) -> fmap (fmap Bytes.fromArray) $ TLS.getNegotiatedProtocol tls.context
  Tls_send_impl_v3 ->
    mkForeignTls $
      \( tls :: Tls,
         bytes :: Bytes.Bytes
         ) -> TLS.sendData tls.context (Bytes.toLazyByteString bytes)
  Tls_decodeCert_impl_v3 ->
    let wrapFailure t = F.Failure Ty.tlsFailureRef (Util.Text.pack t) unitValue
        decoded :: Bytes.Bytes -> Either String PEM
        decoded bytes = case pemParseLBS $ Bytes.toLazyByteString bytes of
          Right (pem : _) -> Right pem
          Right [] -> Left "no PEM found"
          Left l -> Left l
        asCert :: PEM -> Either String X.SignedCertificate
        asCert pem = X.decodeSignedCertificate $ pemContent pem
     in mkForeignTlsE $
          \(bytes :: Bytes.Bytes) -> pure $ mapLeft wrapFailure $ (decoded >=> asCert) bytes
  Tls_encodeCert -> mkForeign $
    \(cert :: X.SignedCertificate) -> pure $ Bytes.fromArray $ X.encodeSignedObject cert
  Tls_decodePrivateKey -> mkForeign $
    \(bytes :: Bytes.Bytes) -> pure $ X.readKeyFileFromMemory $ L.toStrict $ Bytes.toLazyByteString bytes
  Tls_encodePrivateKey -> mkForeign $
    \(privateKey :: X.PrivKey) -> pure $ Util.Text.toUtf8 $ Util.Text.pack $ show privateKey
  Tls_receive_impl_v3 -> mkForeignTls $
    \(tls :: Tls) -> do
      bs <- TLS.recvData tls.context
      pure $ Bytes.fromArray bs
  Tls_terminate_impl_v3 -> mkForeignTls $
    \(tls :: Tls) -> TLS.bye tls.context
  Code_validateLinks -> mkForeignExn $
    \(lsgs0 :: [(Referent, Referenced ANF.Code)]) -> do
      let f (msg, rs) =
            F.Failure Ty.miscFailureRef (Util.Text.fromText msg) rs
      pure . first f . checkGroupHashes $ second dereference <$> lsgs0
  Code_dependencies -> mkForeign $
    \(dereference -> ANF.CodeRep sg _) ->
      -- note: it's not correct to use the stored references of a
      -- `Referenced Code` because they may over-estimate the actual
      -- occurrences.
      pure $ Ref <$> ANF.groupTermLinks sg
  Code_serialize -> mkForeign $
    \(co :: Referenced ANF.Code) ->
      pure . Bytes.fromArray $ ANF.serializeCode False co
  Code_serialize_versioned -> mkForeign $
    \(ver :: Word64, co :: Referenced ANF.Code) ->
      ANF.serializeCodeWithVersion ver False co >>= \case
        Left err -> die [] err
        Right bs -> pure $ Bytes.fromLazyByteString bs
  Code_deserialize ->
    mkForeign $ ANF.deserializeCode . Bytes.toArray
  Code_display -> mkForeign $
    \(nm, (dereference -> ANF.CodeRep sg _)) ->
      pure $ ANF.prettyGroup @Symbol (Util.Text.unpack nm) sg ""
  Value_dependencies ->
    mkForeign $
      pure . fmap (WrapReferent . Ref) . ANF.valueTermLinks . dereference
  Value_serialize ->
    mkForeign $
      pure . Bytes.fromArray . ANF.serializeValue
  Value_serialize_versioned ->
    mkForeign $
      fmap Bytes.fromLazyByteString . uncurry ANF.serializeValueWithVersion
  Value_deserialize ->
    mkForeign $ ANF.deserializeValue . Bytes.toByteString
  Crypto_HashAlgorithm_Sha3_512 -> mkHashAlgorithm "Sha3_512" Hash.SHA3_512
  Crypto_HashAlgorithm_Sha3_256 -> mkHashAlgorithm "Sha3_256" Hash.SHA3_256
  Crypto_HashAlgorithm_Sha2_512 -> mkHashAlgorithm "Sha2_512" Hash.SHA512
  Crypto_HashAlgorithm_Sha2_256 -> mkHashAlgorithm "Sha2_256" Hash.SHA256
  Crypto_HashAlgorithm_Sha1 -> mkHashAlgorithm "Sha1" Hash.SHA1
  Crypto_HashAlgorithm_Blake2b_512 -> mkHashAlgorithm "Blake2b_512" Hash.Blake2b_512
  Crypto_HashAlgorithm_Blake2b_256 -> mkHashAlgorithm "Blake2b_256" Hash.Blake2b_256
  Crypto_HashAlgorithm_Blake2s_256 -> mkHashAlgorithm "Blake2s_256" Hash.Blake2s_256
  Crypto_HashAlgorithm_Md5 -> mkHashAlgorithm "Md5" Hash.MD5
  Crypto_hashBytes -> mkForeign $
    \(HashAlgorithm _ alg, b :: Bytes.Bytes) ->
      let ctx = Hash.hashInitWith alg
       in pure . Bytes.fromArray . Hash.hashFinalize $ Hash.hashUpdates ctx (Bytes.byteStringChunks b)
  Crypto_hmacBytes -> mkForeign $
    \(HashAlgorithm _ alg, key :: Bytes.Bytes, msg :: Bytes.Bytes) ->
      let out = u alg $ HMAC.hmac (Bytes.toArray @BA.Bytes key) (Bytes.toArray @BA.Bytes msg)
          u :: a -> HMAC.HMAC a -> HMAC.HMAC a
          u _ h = h -- to help typechecker along
       in pure $ Bytes.fromArray out
  Crypto_hash -> mkForeign $
    \(HashAlgorithm _ alg, x) ->
      let hashlazy ::
            (Hash.HashAlgorithm a) =>
            a ->
            L.ByteString ->
            Hash.Digest a
          hashlazy _ l = Hash.hashlazy l
       in pure . Bytes.fromArray . hashlazy alg . ANF.serializeValueForHash $ dereference x
  Crypto_hmac -> mkForeign $
    \(HashAlgorithm _ alg, key, x) ->
      let hmac ::
            (Hash.HashAlgorithm a) => a -> L.ByteString -> HMAC.HMAC a
          hmac _ s =
            HMAC.finalize
              . HMAC.updates
                (HMAC.initialize $ Bytes.toArray @BA.Bytes key)
              $ L.toChunks s
       in pure . Bytes.fromArray . hmac alg . ANF.serializeValueForHash $ dereference x
  Crypto_Ed25519_sign_impl ->
    mkForeign $
      pure . signEd25519Wrapper
  Crypto_Ed25519_verify_impl ->
    mkForeign $
      pure . verifyEd25519Wrapper
  Crypto_P256_publicKey_impl ->
    mkForeign $
      pure . deriveP256PublicKeyWrapper
  Crypto_P256_signSha256_impl ->
    mkForeign $
      pure . signP256Sha256Wrapper
  Crypto_P256_verifySha256_impl ->
    mkForeign $
      pure . verifyP256Sha256Wrapper
  Crypto_Rsa_sign_impl ->
    mkForeign $
      pure . signRsaWrapper
  Crypto_Rsa_verify_impl ->
    mkForeign $
      pure . verifyRsaWrapper
  Crypto_Argon2_HashRaw ->
    mkForeign $
      pure . argon2HashRawWrapper
  Crypto_Argon2_VerifyRaw ->
    mkForeign $
      pure . argon2VerifyRawWrapper
  Universal_murmurHash ->
    mkForeign $
      pure . asWord64 . hash64 . ANF.serializeValueForHash . dereference
  Universal_murmurHashUntyped ->
    mkForeign $ pure . asWord64 . ANFH.hash64ValueUntyped
  IO_randomBytes -> mkForeign $
    \n -> Bytes.fromArray <$> getRandomBytes @IO @ByteString n
  Bytes_zlib_compress -> mkForeign $ pure . Bytes.zlibCompress
  Bytes_gzip_compress -> mkForeign $ pure . Bytes.gzipCompress
  Bytes_zstd_compress -> mkForeign $ \(level, bs) -> pure $ Bytes.zstdCompress level bs
  Bytes_zlib_decompress -> mkForeign $ \bs ->
    catchAll (pure (Bytes.zlibDecompress bs))
  Bytes_gzip_decompress -> mkForeign $ \bs ->
    catchAll (pure (Bytes.gzipDecompress bs))
  Bytes_zstd_decompress -> mkForeign $ \bs ->
    catchAll (pure (Bytes.zstdDecompress bs))
  Bytes_toBase16 -> mkForeign $ pure . Bytes.toBase16
  Bytes_toBase32 -> mkForeign $ pure . Bytes.toBase32
  Bytes_toBase64 -> mkForeign $ pure . Bytes.toBase64
  Bytes_toBase64UrlUnpadded -> mkForeign $ pure . Bytes.toBase64UrlUnpadded
  Bytes_fromBase16 ->
    mkForeign $
      pure . mapLeft Util.Text.fromText . Bytes.fromBase16
  Bytes_fromBase32 ->
    mkForeign $
      pure . mapLeft Util.Text.fromText . Bytes.fromBase32
  Bytes_fromBase64 ->
    mkForeign $
      pure . mapLeft Util.Text.fromText . Bytes.fromBase64
  Bytes_fromBase64UrlUnpadded ->
    mkForeign $
      pure . mapLeft Util.Text.fromText . Bytes.fromBase64UrlUnpadded
  Bytes_decodeNat64be -> mkForeign $ pure . Bytes.decodeNat64be
  Bytes_decodeNat64le -> mkForeign $ pure . Bytes.decodeNat64le
  Bytes_decodeNat32be -> mkForeign $ pure . Bytes.decodeNat32be
  Bytes_decodeNat32le -> mkForeign $ pure . Bytes.decodeNat32le
  Bytes_decodeNat16be -> mkForeign $ pure . Bytes.decodeNat16be
  Bytes_decodeNat16le -> mkForeign $ pure . Bytes.decodeNat16le
  Bytes_encodeNat64be -> mkForeign $ pure . Bytes.encodeNat64be
  Bytes_encodeNat64le -> mkForeign $ pure . Bytes.encodeNat64le
  Bytes_encodeNat32be -> mkForeign $ pure . Bytes.encodeNat32be
  Bytes_encodeNat32le -> mkForeign $ pure . Bytes.encodeNat32le
  Bytes_encodeNat16be -> mkForeign $ pure . Bytes.encodeNat16be
  Bytes_encodeNat16le -> mkForeign $ pure . Bytes.encodeNat16le
  MutableArray_copyTo_force -> mkForeignExn $
    \(dst, doff, src, soff, l) ->
      let name = "MutableArray.copyTo!"
       in if l == 0
            then pure (Right ())
            else
              checkRange name (PA.sizeofMutableArray dst) doff l $
                checkRange name (PA.sizeofMutableArray src) soff l $
                  Right
                    <$> PA.copyMutableArray @IO @Val
                      dst
                      (fromIntegral doff)
                      src
                      (fromIntegral soff)
                      (fromIntegral l)
  MutableByteArray_copyTo_force -> mkForeignExn $
    \(dst, doff, src, soff, l) ->
      let name = "MutableByteArray.copyTo!"
       in if l == 0
            then pure (Right ())
            else do
              sizeofDst <- PA.getSizeofMutableByteArray dst
              sizeofSrc <- PA.getSizeofMutableByteArray src
              checkRange name sizeofDst doff l $
                checkRange name sizeofSrc soff l $
                  Right
                    <$> PA.copyMutableByteArray @IO
                      dst
                      (fromIntegral doff)
                      src
                      (fromIntegral soff)
                      (fromIntegral l)
  ImmutableArray_copyTo_force -> mkForeignExn $
    \(dst, doff, src, soff, l) ->
      let name = "ImmutableArray.copyTo!"
       in if l == 0
            then pure (Right ())
            else
              checkRange name (PA.sizeofMutableArray dst) doff l $
                checkRange name (PA.sizeofArray src) soff l $
                  Right
                    <$> PA.copyArray @IO @Val
                      dst
                      (fromIntegral doff)
                      src
                      (fromIntegral soff)
                      (fromIntegral l)
  ImmutableArray_size ->
    mkForeign $
      pure . fromIntegral @Int @Word64 . PA.sizeofArray @Val
  MutableArray_size ->
    mkForeign $
      pure . fromIntegral @Int @Word64 . PA.sizeofMutableArray @PA.RealWorld @Val
  ImmutableByteArray_size ->
    mkForeign $
      pure . fromIntegral @Int @Word64 . PA.sizeofByteArray
  MutableByteArray_size ->
    mkForeign $
      fmap (fromIntegral @Int @Word64) . PA.getSizeofMutableByteArray
  ImmutableByteArray_copyTo_force -> mkForeignExn $
    \(dst, doff, src, soff, l) ->
      let name = "ImmutableByteArray.copyTo!"
       in if l == 0
            then pure (Right ())
            else do
              sizeofDst <- PA.getSizeofMutableByteArray dst
              checkRange name sizeofDst doff l $
                checkRange name (PA.sizeofByteArray src) soff l $
                  Right
                    <$> PA.copyByteArray @IO
                      dst
                      (fromIntegral doff)
                      src
                      (fromIntegral soff)
                      (fromIntegral l)
  MutableArray_read ->
    mkForeignExn $
      checkedRead "MutableArray.read"
  MutableByteArray_read8 ->
    mkForeignExn $
      checkedRead8 "MutableByteArray.read8"
  MutableByteArray_read16be ->
    mkForeignExn $
      checkedRead16 BigEndian "MutableByteArray.read16be"
  MutableByteArray_read24be ->
    mkForeignExn $
      checkedRead24 BigEndian "MutableByteArray.read24be"
  MutableByteArray_read32be ->
    mkForeignExn $
      checkedRead32 BigEndian "MutableByteArray.read32be"
  MutableByteArray_read40be ->
    mkForeignExn $
      checkedRead40 BigEndian "MutableByteArray.read40be"
  MutableByteArray_read64be ->
    mkForeignExn $
      checkedRead64 BigEndian "MutableByteArray.read64be"
  MutableByteArray_read16le ->
    mkForeignExn $
      checkedRead16 LittleEndian "MutableByteArray.read16le"
  MutableByteArray_read24le ->
    mkForeignExn $
      checkedRead24 LittleEndian "MutableByteArray.read24le"
  MutableByteArray_read32le ->
    mkForeignExn $
      checkedRead32 LittleEndian "MutableByteArray.read32le"
  MutableByteArray_read40le ->
    mkForeignExn $
      checkedRead40 LittleEndian "MutableByteArray.read40le"
  MutableByteArray_read64le ->
    mkForeignExn $
      checkedRead64 LittleEndian "MutableByteArray.read64le"
  MutableArray_write ->
    mkForeignExn $
      checkedWrite "MutableArray.write"
  MutableByteArray_write8 ->
    mkForeignExn $
      checkedWrite8 "MutableByteArray.write8"
  MutableByteArray_write16be ->
    mkForeignExn $
      checkedWrite16 BigEndian "MutableByteArray.write16be"
  MutableByteArray_write32be ->
    mkForeignExn $
      checkedWrite32 BigEndian "MutableByteArray.write32be"
  MutableByteArray_write64be ->
    mkForeignExn $
      checkedWrite64 BigEndian "MutableByteArray.write64be"
  MutableByteArray_write16le ->
    mkForeignExn $
      checkedWrite16 LittleEndian "MutableByteArray.write16le"
  MutableByteArray_write32le ->
    mkForeignExn $
      checkedWrite32 LittleEndian "MutableByteArray.write32le"
  MutableByteArray_write64le ->
    mkForeignExn $
      checkedWrite64 LittleEndian "MutableByteArray.write64le"
  ImmutableArray_read ->
    mkForeignExn $
      checkedIndex "ImmutableArray.read"
  ImmutableByteArray_read8 ->
    mkForeignExn $
      checkedIndex8 "ImmutableByteArray.read8"
  ImmutableByteArray_read16be ->
    mkForeignExn $
      checkedIndex16 BigEndian "ImmutableByteArray.read16be"
  ImmutableByteArray_read24be ->
    mkForeignExn $
      checkedIndex24 BigEndian "ImmutableByteArray.read24be"
  ImmutableByteArray_read32be ->
    mkForeignExn $
      checkedIndex32 BigEndian "ImmutableByteArray.read32be"
  ImmutableByteArray_read40be ->
    mkForeignExn $
      checkedIndex40 BigEndian "ImmutableByteArray.read40be"
  ImmutableByteArray_read64be ->
    mkForeignExn $
      checkedIndex64 BigEndian "ImmutableByteArray.read64be"
  ImmutableByteArray_read16le ->
    mkForeignExn $
      checkedIndex16 LittleEndian "ImmutableByteArray.read16le"
  ImmutableByteArray_read24le ->
    mkForeignExn $
      checkedIndex24 LittleEndian "ImmutableByteArray.read24le"
  ImmutableByteArray_read32le ->
    mkForeignExn $
      checkedIndex32 LittleEndian "ImmutableByteArray.read32le"
  ImmutableByteArray_read40le ->
    mkForeignExn $
      checkedIndex40 LittleEndian "ImmutableByteArray.read40le"
  ImmutableByteArray_read64le ->
    mkForeignExn $
      checkedIndex64 LittleEndian "ImmutableByteArray.read64le"
  MutableByteArray_freeze_force ->
    mkForeign PA.unsafeFreezeByteArray
  MutableArray_freeze_force ->
    mkForeign $
      PA.unsafeFreezeArray @IO @Val
  MutableByteArray_freeze -> mkForeignExn $
    \(src, off, len) ->
      if len == 0
        then fmap Right . PA.unsafeFreezeByteArray =<< PA.newByteArray 0
        else do
          sizeof <- PA.getSizeofMutableByteArray src
          checkRange "MutableByteArray.freeze" sizeof off len $
            Right <$> PA.freezeByteArray src (fromIntegral off) (fromIntegral len)
  MutableArray_freeze -> mkForeignExn $
    \(src :: PA.MutableArray PA.RealWorld Val, off, len) ->
      if len == 0
        then fmap Right . PA.unsafeFreezeArray =<< PA.newArray 0 emptyVal
        else
          checkRange "MutableArray.freeze" (PA.sizeofMutableArray src) off len $
            Right <$> PA.freezeArray src (fromIntegral off) (fromIntegral len)
  MutableByteArray_length ->
    mkForeign $
      PA.getSizeofMutableByteArray
  ImmutableByteArray_length ->
    mkForeign $
      pure . PA.sizeofByteArray
  ImmutableByteArray_toBytes -> mkForeignExn $ \(ba :: PA.ByteArray, off, len) ->
    if len == 0
      then pure (Right Bytes.empty)
      else
        checkRange "ImmutableByteArray_toBytes" (PA.sizeofByteArray ba) off len $
          pure $
            Right $
              Bytes.fromByteArray (fromIntegral off) (fromIntegral len) ba
  ImmutableByteArray_fromBytes -> mkForeign $ \(ba :: Bytes.Bytes) ->
    evaluate $ Bytes.toByteArray ba
  PinnedByteArray_cast -> mkForeign $ \case
    PinnedHeap ba -> pure ba
    -- (a mapped file or memory from C isn't a heap byte array; the type
    -- has no Exception, so this is a crash, as a failed check would be)
    PinnedOut _ -> die [] "PinnedByteArray.cast: the bytes are outside the heap (a mapped file or memory from C)"
  IO_array -> mkForeign $
    \n -> PA.newArray n emptyVal
  IO_arrayOf -> mkForeign $
    \(v :: Val, n) -> PA.newArray n v
  -- zeroed, so a read before any write is defined, and a Scope.run stays pure
  IO_bytearray -> mkForeign $
    \sz -> do
      arr <- PA.newByteArray sz
      PA.fillByteArray arr 0 sz 0
      pure arr
  IO_bytearrayOf -> mkForeign $
    \(init, sz) -> do
      arr <- PA.newByteArray sz
      PA.fillByteArray arr 0 sz init
      pure arr
  IO_pinnedByteArray -> mkForeign $
    \sz -> do
      arr <- PA.newPinnedByteArray sz
      PA.fillByteArray arr 0 sz 0
      pure arr
  IO_pinnedByteArrayOf -> mkForeign $
    \(init, sz) -> do
      arr <- PA.newPinnedByteArray sz
      PA.fillByteArray arr 0 sz init
      pure arr
  Scope_array -> mkForeign $
    \n -> PA.newArray n emptyVal
  Scope_arrayOf -> mkForeign $
    \(v :: Val, n) -> PA.newArray n v
  -- zeroed, so a read before any write is defined, and a Scope.run stays pure
  Scope_bytearray -> mkForeign $
    \sz -> do
      arr <- PA.newByteArray sz
      PA.fillByteArray arr 0 sz 0
      pure arr
  Scope_bytearrayOf -> mkForeign $
    \(init, sz) -> do
      arr <- PA.newByteArray sz
      PA.fillByteArray arr 0 sz init
      pure arr
  Scope_pinnedByteArray -> mkForeign $
    \sz -> do
      arr <- PA.newPinnedByteArray sz
      PA.fillByteArray arr 0 sz 0
      pure arr
  Scope_pinnedByteArrayOf -> mkForeign $
    \(init, sz) -> do
      arr <- PA.newPinnedByteArray sz
      PA.fillByteArray arr 0 sz init
      pure arr
  Text_patterns_literal -> mkForeign $
    \txt -> evaluate . TPat.cpattern $ TPat.Literal txt
  Text_patterns_digit ->
    mkForeign $
      let v = TPat.cpattern (TPat.Char (TPat.CharRange '0' '9')) in \() -> pure v
  Text_patterns_letter ->
    mkForeign $
      let v = TPat.cpattern (TPat.Char (TPat.CharClass TPat.Letter)) in \() -> pure v
  Text_patterns_space ->
    mkForeign $
      let v = TPat.cpattern (TPat.Char (TPat.CharClass TPat.Whitespace)) in \() -> pure v
  Text_patterns_punctuation ->
    mkForeign $
      let v = TPat.cpattern (TPat.Char (TPat.CharClass TPat.Punctuation)) in \() -> pure v
  Text_patterns_anyChar ->
    mkForeign $
      let v = TPat.cpattern (TPat.Char TPat.Any) in \() -> pure v
  Text_patterns_eof ->
    mkForeign $
      let v = TPat.cpattern TPat.Eof in \() -> pure v
  Text_patterns_charRange -> mkForeign $
    \(beg, end) -> evaluate . TPat.cpattern . TPat.Char $ TPat.CharRange beg end
  Text_patterns_notCharRange -> mkForeign $
    \(beg, end) -> evaluate . TPat.cpattern . TPat.Char . TPat.Not $ TPat.CharRange beg end
  Text_patterns_charIn -> mkForeign $ \ccs -> do
    cs <- for ccs $ \case
      CharVal c -> pure c
      _ -> die [] "Text.patterns.charIn: non-character closure"
    evaluate . TPat.cpattern . TPat.Char $ TPat.CharSet cs
  Text_patterns_notCharIn -> mkForeign $ \ccs -> do
    cs <- for ccs $ \case
      CharVal c -> pure c
      _ -> die [] "Text.patterns.notCharIn: non-character closure"
    evaluate . TPat.cpattern . TPat.Char . TPat.Not $ TPat.CharSet cs
  Pattern_many -> mkForeign $
    \(TPat.CP p _) -> evaluate . TPat.cpattern $ TPat.Many False p
  Pattern_many_corrected -> mkForeign $
    \(TPat.CP p _) -> evaluate . TPat.cpattern $ TPat.Many True p
  Pattern_capture -> mkForeign $
    \(TPat.CP p _) -> evaluate . TPat.cpattern $ TPat.Capture p
  Pattern_captureAs -> mkForeign $
    \(t, (TPat.CP p _)) -> evaluate . TPat.cpattern $ TPat.CaptureAs t p
  Pattern_join -> mkForeign $ \ps ->
    evaluate . TPat.cpattern . TPat.Join $ map (\(TPat.CP p _) -> p) ps
  Pattern_or -> mkForeign $
    \(TPat.CP l _, TPat.CP r _) -> evaluate . TPat.cpattern $ TPat.Or l r
  Pattern_lookahead -> mkForeign $
    \(TPat.CP p _) -> evaluate . TPat.cpattern $ TPat.Lookahead p
  Pattern_negativeLookahead -> mkForeign $
    \(TPat.CP p _) -> evaluate . TPat.cpattern $ TPat.NegativeLookahead p
  Pattern_replicate -> mkForeign $
    \(m0 :: Word64, n0 :: Word64, TPat.CP p _) ->
      let m = fromIntegral m0; n = fromIntegral n0
       in evaluate . TPat.cpattern $ TPat.Replicate m n p
  Pattern_run -> mkForeign $
    \(TPat.CP _ matcher, input :: Text) -> pure $ matcher input
  Pattern_isMatch -> mkForeign $
    \(TPat.CP _ matcher, input :: Text) -> pure . isJust $ matcher input
  Char_Class_any -> mkForeign $ \() -> pure TPat.Any
  Char_Class_not -> mkForeign $ pure . TPat.Not
  Char_Class_and -> mkForeign $ \(a, b) -> pure $ TPat.Intersect a b
  Char_Class_or -> mkForeign $ \(a, b) -> pure $ TPat.Union a b
  Char_Class_range -> mkForeign $ \(a, b) -> pure $ TPat.CharRange a b
  Char_Class_anyOf -> mkForeign $ \ccs -> do
    cs <- for ccs $ \case
      CharVal c -> pure c
      _ -> die [] "Text.patterns.charIn: non-character closure"
    evaluate $ TPat.CharSet cs
  Char_Class_alphanumeric -> mkForeign $ \() -> pure (TPat.CharClass TPat.AlphaNum)
  Char_Class_upper -> mkForeign $ \() -> pure (TPat.CharClass TPat.Upper)
  Char_Class_lower -> mkForeign $ \() -> pure (TPat.CharClass TPat.Lower)
  Char_Class_whitespace -> mkForeign $ \() -> pure (TPat.CharClass TPat.Whitespace)
  Char_Class_control -> mkForeign $ \() -> pure (TPat.CharClass TPat.Control)
  Char_Class_printable -> mkForeign $ \() -> pure (TPat.CharClass TPat.Printable)
  Char_Class_mark -> mkForeign $ \() -> pure (TPat.CharClass TPat.MarkChar)
  Char_Class_number -> mkForeign $ \() -> pure (TPat.CharClass TPat.Number)
  Char_Class_punctuation -> mkForeign $ \() -> pure (TPat.CharClass TPat.Punctuation)
  Char_Class_symbol -> mkForeign $ \() -> pure (TPat.CharClass TPat.Symbol)
  Char_Class_separator -> mkForeign $ \() -> pure (TPat.CharClass TPat.Separator)
  Char_Class_letter -> mkForeign $ \() -> pure (TPat.CharClass TPat.Letter)
  Char_Class_is -> mkForeign $ \(cl, c) -> evaluate $ TPat.charPatternPred cl c
  Text_patterns_char -> mkForeign $ \c ->
    let v = TPat.cpattern (TPat.Char c) in pure v
  Text_patterns_lookbehind1 -> mkForeign $ \cp ->
    let v = TPat.cpattern (TPat.Lookbehind1 cp) in pure v
  Text_patterns_negativeLookbehind1 -> mkForeign $ \cp ->
    let v = TPat.cpattern (TPat.NegativeLookbehind1 cp) in pure v
  Map_tip -> mkForeign $ \() -> pure (Map.empty @Val @Val)
  Map_bin -> mkForeign $ \(sz :: Word64, k :: Val, v :: Val, l, r) ->
    pure (Map.Bin (fromIntegral sz) k v l r)
  Map_insert -> mkForeign $ \(k :: Val, v :: Val, m :: Map Val Val) ->
    evaluate $ Map.insert k v m
  Map_lookup -> mkForeign $ \(k :: Val, v :: Map Val Val) ->
    evaluate $ Map.lookup k v
  Map_fromList -> mkForeign $ \(l :: [(Val, Val)]) ->
    evaluate $ Map.fromList l
  Map_eq -> mkForeign $ \(l :: Map Val Val, r :: Map Val Val) ->
    pure $ l == r
  Map_union -> mkForeign $ \(l :: Map Val Val, r :: Map Val Val) ->
    evaluate $ Map.union l r
  Map_intersect -> mkForeign $ \(l :: Map Val Val, r :: Map Val Val) ->
    evaluate $ Map.intersection l r
  Map_toList -> mkForeign $ \(m :: Map Val Val) ->
    evaluate . forceListSpine $ Map.toList m
  List_range -> mkForeign $ \(m :: Word64, n :: Word64) ->
    let sz
          | m < n = fromIntegral $ n - m
          | otherwise = 0
        mk i = NatVal $ m + fromIntegral i
     in evaluate (Sq.fromFunction sz mk)
  List_sort -> mkForeign $ \(l :: USeq) -> pure $ Sq.unstableSort l
  Multimap_fromList -> mkForeign $ \(l :: [(Val, Val)]) -> do
    let listVals = l <&> \(k, v) -> (k, Sq.singleton v)
    -- Haskell Map.fromList calls the semigroup in reverse order, so we correct for it by flipping.
    let result :: Map Val Val = Map.map encodeVal $ Map.fromListWith (flip (<>)) listVals
    evaluate result
  Set_fromList -> mkForeign $ \(l :: [Val]) -> do
    m <- evaluate $ Map.fromList $ zip l (repeat unitValue)
    pure . Data1 TT.setWrapTag $ encodeVal m
  Set_union -> mkForeign $ \case
    (Data1 _ vl, Data1 _ vr) -> do
      (l :: Map Val Val) <- decodeVal vl
      (r :: Map Val Val) <- decodeVal vr
      m <- evaluate $ Map.union l r
      pure . Data1 TT.setWrapTag $ encodeVal m
    _ -> die [] "Set.union: bad closure"
  Set_intersect -> mkForeign $ \case
    (Data1 _ vl, Data1 _ vr) -> do
      (l :: Map Val Val) <- decodeVal vl
      (r :: Map Val Val) <- decodeVal vr
      m <- evaluate $ Map.intersection l r
      pure . Data1 TT.setWrapTag $ encodeVal m
    _ -> die [] "Set.insersect: bad closure"
  Set_toList -> mkForeign $ \case
    (Data1 _ vs) -> do
      (s :: Map Val Val) <- decodeVal vs
      evaluate . forceListSpine $ Map.keys s
    _ -> die [] "Set.toList: bad closure"
  Json_toText -> mkForeign $ \(clo :: Closure) ->
    emitJson clo
  Json_unconsText -> mkForeignExn $ \(txt :: Text) ->
    pure . bimap mkErr (second encodeVal) $ parseJson txt
    where
      mkErr err = F.Failure Ty.parseErrorRef msg errv
        where
          msg = renderJsonParseError err
          errv = encodeJsonParseError err
  Json_tryUnconsText -> mkForeign $ \(txt :: Text) ->
    pure . bimap encodeJsonParseError (second encodeVal) $ parseJson txt
  Integer_fromText -> mkForeign $ \(txt :: Text) -> pure . encodeVal $ case (readMaybe (unpack txt) :: Maybe Integer) of
    Just n -> someVal (encodeVal n)
    Nothing -> noneVal
  Integer_unsafeFromText -> mkForeign $ \(txt :: Text) -> case readMaybe (unpack txt) of
    Just n -> pure $ encodeVal (n :: Integer)
    Nothing -> die [] "Integer.unsafeFromText: invalid integer"
  Integer_toText -> mkForeign $ \(n :: Integer) -> pure $ encodeVal (show n)
  Integer_fromInt -> mkForeign $ \(n :: Int) -> pure $ encodeVal (fromIntegral n :: Integer)
  Integer_toInt -> mkForeign $ \(n :: Integer) -> pure $ encodeVal (fromIntegral n :: Int)
  Integer_add -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l + r)
  Integer_sub -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l - r)
  Integer_mul -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l * r)
  Integer_div -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l `div` r)
  Integer_mod -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l `mod` r)
  Integer_pow -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l ^ r)
  Integer_shl -> mkForeign $ \(l :: Integer, r) -> pure $ encodeVal (l `shiftL` r)
  Integer_shr -> mkForeign $ \(l :: Integer, r) -> pure $ encodeVal (l `shiftR` r)
  Integer_and -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l .&. r)
  Integer_or -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l .|. r)
  Integer_xor -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l `xor` r)
  Integer_popCount -> mkForeign $ \(n :: Integer) -> pure $ encodeVal (popCount n)
  Integer_truncate0 -> mkForeign $ \(n :: Integer) -> pure $ encodeVal (fromIntegral (max 0 n) :: Natural)
  Integer_isEven -> mkForeign $ \(n :: Integer) -> pure $ encodeVal (even n)
  Integer_isOdd -> mkForeign $ \(n :: Integer) -> pure $ encodeVal (odd n)
  Integer_eq -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l == r)
  Integer_lt -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l < r)
  Integer_le -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l <= r)
  Integer_gt -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l > r)
  Integer_ge -> mkForeign $ \(l :: Integer, r :: Integer) -> pure $ encodeVal (l >= r)
  Integer_neg -> mkForeign $ \(n :: Integer) -> pure $ encodeVal (-n)
  Integer_abs -> mkForeign $ \(n :: Integer) -> pure $ encodeVal (abs n)
  Integer_signum -> mkForeign $ \(n :: Integer) -> pure $ encodeVal (fromIntegral (signum n) :: Int)
  Integer_toFloat -> mkForeign $ \(n :: Integer) -> pure $ encodeVal (fromIntegral n :: Double)
  Natural_unsafeFromText -> mkForeign $ \(txt :: Text) -> case readMaybe (unpack txt) of
    Just n -> pure $ encodeVal (n :: Natural)
    Nothing -> die [] "Natural.unsafeFromText: invalid natural"
  Natural_fromText -> mkForeign $ \(txt :: Text) -> pure . encodeVal $ case (readMaybe (unpack txt) :: Maybe Natural) of
    Just n -> someVal (encodeVal n)
    Nothing -> noneVal
  Natural_toText -> mkForeign $ \(n :: Natural) -> pure $ encodeVal (show n)
  Natural_fromNat -> mkForeign $ \(n :: Word64) -> pure $ encodeVal (fromIntegral n :: Natural)
  Natural_toNat -> mkForeign $ \(n :: Natural) -> pure $ encodeVal (fromIntegral n :: Word64)
  Natural_toFloat -> mkForeign $ \(n :: Natural) -> pure $ encodeVal (fromIntegral n :: Double)
  Natural_add -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l + r)
  Natural_sub -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l - r)
  Natural_mul -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l * r)
  Natural_div -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l `div` r)
  Natural_mod -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l `mod` r)
  Natural_pow -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l ^ r)
  Natural_shl -> mkForeign $ \(l :: Natural, r) -> pure $ encodeVal (l `shiftL` r)
  Natural_shr -> mkForeign $ \(l :: Natural, r) -> pure $ encodeVal (l `shiftR` r)
  Natural_and -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l .&. r)
  Natural_or -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l .|. r)
  Natural_xor -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l `xor` r)
  Natural_popCount -> mkForeign $ \(n :: Natural) -> pure $ encodeVal (popCount n)
  Natural_isEven -> mkForeign $ \(n :: Natural) -> pure $ encodeVal (even n)
  Natural_isOdd -> mkForeign $ \(n :: Natural) -> pure $ encodeVal (odd n)
  Natural_eq -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l == r)
  Natural_lt -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l < r)
  Natural_le -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l <= r)
  Natural_gt -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l > r)
  Natural_ge -> mkForeign $ \(l :: Natural, r :: Natural) -> pure $ encodeVal (l >= r)
  FFI_openDLL -> mkForeignIOExn $ \(fname :: Text) ->
    evaluate =<< openDLL (unpack fname)
  FFI_int64 -> mkForeign \() -> pure I64
  FFI_int32 -> mkForeign \() -> pure I32
  FFI_int16 -> mkForeign \() -> pure I16
  FFI_int8 -> mkForeign \() -> pure I8
  FFI_uint64 -> mkForeign \() -> pure U64
  FFI_uint32 -> mkForeign \() -> pure U32
  FFI_uint16 -> mkForeign \() -> pure U16
  FFI_uint8 -> mkForeign \() -> pure U8
  FFI_double -> mkForeign \() -> pure D64
  FFI_float -> mkForeign \() -> pure F32
  FFI_void -> mkForeign \() -> pure Void
  FFI_ptr -> mkForeign \() -> pure Ptr
  FFI_pinnedByteArray -> mkForeign \() -> pure $ MBArr
  FFI_base -> mkForeign $ \(a, r) -> evaluate $ FFSpec [a] r Nothing
  FFI_baseIO -> mkForeign $ \(a, r) -> evaluate $ FFSpec [a] r Nothing
  FFI_arr -> mkForeign $ \(t, FFSpec ts r fixed) ->
    evaluate $ FFSpec (t : ts) r (fmap (\n -> if n == maxBound then n else n + 1) fixed)
  FFI_Spec_variadic -> mkForeign $ \(n, spec) -> evaluate $ spec {ffFixedArgs = Just n}
  -- The spec only fixes the phantom type of the resulting @FFI.Func a@;
  -- marshalling a function-pointer argument needs just the pointer.
  FFI_funcType -> mkForeign $ \(_ :: FFSpec) -> pure Fun
  FFI_freeCallback -> mkForeign $ \(cf :: CDynFunc) -> freeCallback cf
  MutablePrimitiveArray_Floats_Scope_new -> mkForeign $ \(n :: Word64) -> P.new P.Floats (fromIntegral n)
  MutablePrimitiveArray_Floats_IO_new -> mkForeign $ \(n :: Word64) -> P.new P.Floats (fromIntegral n)
  MutablePrimitiveArray_Ints_Scope_new -> mkForeign $ \(n :: Word64) -> P.new P.Ints (fromIntegral n)
  MutablePrimitiveArray_Ints_IO_new -> mkForeign $ \(n :: Word64) -> P.new P.Ints (fromIntegral n)
  MutablePrimitiveArray_Nats_Scope_new -> mkForeign $ \(n :: Word64) -> P.new P.Nats (fromIntegral n)
  MutablePrimitiveArray_Nats_IO_new -> mkForeign $ \(n :: Word64) -> P.new P.Nats (fromIntegral n)
  MutablePrimitiveArray_Bits_Scope_new -> mkForeign $ \(n :: Word64) -> P.new P.Bits (fromIntegral n)
  MutablePrimitiveArray_Bits_IO_new -> mkForeign $ \(n :: Word64) -> P.new P.Bits (fromIntegral n)
  MutablePrimitiveArray_Nats_Scope_new8 -> mkForeign $ \(n :: Word64) -> P.newOf P.Nats P.W8 (fromIntegral n)
  MutablePrimitiveArray_Nats_IO_new8 -> mkForeign $ \(n :: Word64) -> P.newOf P.Nats P.W8 (fromIntegral n)
  MutablePrimitiveArray_Nats_Scope_new16 -> mkForeign $ \(n :: Word64) -> P.newOf P.Nats P.W16 (fromIntegral n)
  MutablePrimitiveArray_Nats_IO_new16 -> mkForeign $ \(n :: Word64) -> P.newOf P.Nats P.W16 (fromIntegral n)
  MutablePrimitiveArray_Nats_Scope_new32 -> mkForeign $ \(n :: Word64) -> P.newOf P.Nats P.W32 (fromIntegral n)
  MutablePrimitiveArray_Nats_IO_new32 -> mkForeign $ \(n :: Word64) -> P.newOf P.Nats P.W32 (fromIntegral n)
  MutablePrimitiveArray_Ints_Scope_new8 -> mkForeign $ \(n :: Word64) -> P.newOf P.Ints P.W8 (fromIntegral n)
  MutablePrimitiveArray_Ints_IO_new8 -> mkForeign $ \(n :: Word64) -> P.newOf P.Ints P.W8 (fromIntegral n)
  MutablePrimitiveArray_Ints_Scope_new16 -> mkForeign $ \(n :: Word64) -> P.newOf P.Ints P.W16 (fromIntegral n)
  MutablePrimitiveArray_Ints_IO_new16 -> mkForeign $ \(n :: Word64) -> P.newOf P.Ints P.W16 (fromIntegral n)
  MutablePrimitiveArray_Ints_Scope_new32 -> mkForeign $ \(n :: Word64) -> P.newOf P.Ints P.W32 (fromIntegral n)
  MutablePrimitiveArray_Ints_IO_new32 -> mkForeign $ \(n :: Word64) -> P.newOf P.Ints P.W32 (fromIntegral n)
  MutablePrimitiveArray_Floats_Scope_new16 -> mkForeign $ \(n :: Word64) -> P.newOf P.Floats P.W16 (fromIntegral n)
  MutablePrimitiveArray_Floats_IO_new16 -> mkForeign $ \(n :: Word64) -> P.newOf P.Floats P.W16 (fromIntegral n)
  MutablePrimitiveArray_Floats_Scope_new32 -> mkForeign $ \(n :: Word64) -> P.newOf P.Floats P.W32 (fromIntegral n)
  MutablePrimitiveArray_Floats_IO_new32 -> mkForeign $ \(n :: Word64) -> P.newOf P.Floats P.W32 (fromIntegral n)
  MutablePrimitiveArray_elementBits -> mkForeign $ \(a :: P.MPrimArr) -> primBits <$> P.kind a <*> P.width a
  PrimitiveArray_elementBits -> mkForeign $ \(a :: P.PrimArr) -> pure (primBits (P.ikind a) (P.iwidth a))
  PrimitiveArray_withElementBits -> mkForeignExn $ \(bits :: Word64, a :: P.PrimArr) ->
    case primWidth (P.ikind a) bits of
      Just w -> Right <$> P.convert w a
      Nothing -> pure (Left (F.Failure Ty.arrayFailureRef "PrimitiveArray.withElementBits: the elements can't be stored in that many bits" (natValue bits)))
  PrimitiveArray_Nats_fromByteArray -> mkForeignExn $ primOfBytes "PrimitiveArray.Nats.fromByteArray" P.Nats
  PrimitiveArray_Ints_fromByteArray -> mkForeignExn $ primOfBytes "PrimitiveArray.Ints.fromByteArray" P.Ints
  PrimitiveArray_Floats_fromByteArray -> mkForeignExn $ primOfBytes "PrimitiveArray.Floats.fromByteArray" P.Floats
  PrimitiveArray_toByteArray -> mkForeign P.toBytesLE
  MutablePrimitiveArray_size -> mkForeign $ \(a :: P.MPrimArr) ->
    fromIntegral @Int @Word64 <$> P.size a
  MutablePrimitiveArray_read -> mkForeignExn $ \(a :: P.MPrimArr, i :: Word64) -> do
    n <- P.size a
    checkBounds "MutablePrimitiveArray.read" n i $
      Right <$> primRead a (fromIntegral i)
  MutablePrimitiveArray_write -> mkForeignExn $ \(a :: P.MPrimArr, i :: Word64, v :: Val) -> do
    n <- P.size a
    checkBounds "MutablePrimitiveArray.write" n i $
      Right <$> primWrite a (fromIntegral i) v
  MutablePrimitiveArray_copyTo -> mkForeignExn $
    \(dst :: P.MPrimArr, doff :: Word64, src :: P.MPrimArr, soff :: Word64, l :: Word64) -> do
      let name = "MutablePrimitiveArray.copyTo"
      dn <- P.size dst
      sn <- P.size src
      checkRange name dn doff l $
        checkRange name sn soff l $
          Right <$> P.copy dst (fromIntegral doff) src (fromIntegral soff) (fromIntegral l)
  MutablePrimitiveArray_fill -> mkForeignExn $
    \(dst :: P.MPrimArr, doff :: Word64, l :: Word64, v :: Val) -> do
      dn <- P.size dst
      k <- P.kind dst
      checkRange "MutablePrimitiveArray.fill" dn doff l $
        Right <$> P.fill dst (fromIntegral doff) (fromIntegral l) (primWord k v)
  MutablePrimitiveArray_freeze -> mkForeign P.freeze
  MutablePrimitiveArray_Scope_thaw -> mkForeign P.thaw
  MutablePrimitiveArray_IO_thaw -> mkForeign P.thaw
  MutablePrimitiveArray_unsafeFreeze -> mkForeign P.unsafeFreeze
  MutablePrimitiveArray_Scope_unsafeThaw -> mkForeign P.unsafeThaw
  MutablePrimitiveArray_IO_unsafeThaw -> mkForeign P.unsafeThaw
  MutablePrimitiveArray_Bits_count -> mkForeignExn $
    \(m :: P.MPrimArr, off :: Word64, l :: Word64) -> do
      n <- P.size m
      checkRange "MutablePrimitiveArray.Bits.count" n off l $
        Right . fromIntegral @Int @Word64 <$> P.countBits m (fromIntegral off) (fromIntegral l)
  Float_mulAdd -> mkForeign $ \(a :: Double, b :: Double, c :: Double) -> pure (c_fma a b c)
  -- the Float nearest the argument that 32 or 16 bits hold: what a write
  -- into an array of that width stores and a read gives back
  Float_round32 -> mkForeign $ \(a :: Double) -> pure (float2Double (double2Float a))
  Float_round16 -> mkForeign $ \(a :: Double) -> pure (castWord64ToDouble (P.doubleFromHalf (P.halfFromDouble (castDoubleToWord64 a))))
  MutablePrimitiveArray_Nats_fromPinnedByteArray8 -> mkForeignExn $ pinnedNats "MutablePrimitiveArray.Nats.fromPinnedByteArray8" P.W8
  MutablePrimitiveArray_Nats_fromPinnedByteArray16 -> mkForeignExn $ pinnedNats "MutablePrimitiveArray.Nats.fromPinnedByteArray16" P.W16
  MutablePrimitiveArray_Nats_fromPinnedByteArray32 -> mkForeignExn $ pinnedNats "MutablePrimitiveArray.Nats.fromPinnedByteArray32" P.W32
  MutablePrimitiveArray_Nats_fromPinnedByteArray -> mkForeignExn $ pinnedNats "MutablePrimitiveArray.Nats.fromPinnedByteArray" P.W64
  MutablePrimitiveArray_Ints_fromRepresentation -> mkForeign $ P.reinterpret P.Ints
  MutablePrimitiveArray_Floats_fromRepresentation -> mkForeignExn $ \(a :: P.MPrimArr) ->
    P.width a >>= \case
      P.W8 -> pure (Left (eightBitFloats "MutablePrimitiveArray.Floats.fromRepresentation"))
      _ -> Right <$> P.reinterpret P.Floats a
  MutablePrimitiveArray_contents -> mkForeign $ \(a :: P.MPrimArr) -> P.dataPtr a
  IO_mmap_read -> mkForeignIOExn $ \(path :: Text) -> PinnedOut <$> mapFile (unpack path) MapRead
  IO_mmap_write -> mkForeignIOExn $ \(path :: Text) -> PinnedOut <$> mapFile (unpack path) MapWrite
  IO_mmap_create -> mkForeignIOExn $ \(path :: Text, n :: Word64) -> PinnedOut <$> mapFile (unpack path) (MapCreate (fromIntegral n))
  PinnedByteArray_flush -> mkForeignIOExn $ \case
    PinnedOut b -> flushBorrowed b
    PinnedHeap _ -> pure ()
  PinnedByteArray_size -> mkForeign $ \(b :: Pinned) -> fromIntegral @Int @Word64 <$> pinnedSize b
  PinnedByteArray_fromForeignPtr -> mkForeign $ \(fp :: FgnPtr.ForeignPtr (), n :: Word64) ->
    pure (PinnedOut (fromForeignPtr fp (fromIntegral n)))
  PrimitiveArray_Floats_fromList -> mkForeign $ primFromList P.Floats
  PrimitiveArray_Ints_fromList -> mkForeign $ primFromList P.Ints
  PrimitiveArray_Nats_fromList -> mkForeign $ primFromList P.Nats
  PrimitiveArray_Bits_fromList -> mkForeign $ primFromList P.Bits
  PrimitiveArray_toList -> mkForeign $ \(a :: P.PrimArr) -> pure (Sq.fromList (primArrVals a))
  PrimitiveArray_size -> mkForeign $ \(a :: P.PrimArr) -> pure (fromIntegral @Int @Word64 (P.isize a))
  PrimitiveArray_Floats_toRepresentation -> mkForeign $ P.recast P.Nats
  PrimitiveArray_Floats_fromRepresentation -> mkForeignExn $ \(a :: P.PrimArr) ->
    if P.iwidth a == P.W8
      then pure (Left (eightBitFloats "PrimitiveArray.Floats.fromRepresentation"))
      else Right <$> P.recast P.Floats a
  PrimitiveArray_Ints_toRepresentation -> mkForeign $ P.recast P.Nats
  PrimitiveArray_Ints_fromRepresentation -> mkForeign $ P.recast P.Ints
  PrimitiveArray_Nats_fromBytes64be -> mkForeignExn $ wordsOfBytes "PrimitiveArray.Nats.fromBytes64be" True
  PrimitiveArray_Nats_fromBytes64le -> mkForeignExn $ wordsOfBytes "PrimitiveArray.Nats.fromBytes64le" False
  Bytes_fromNats64be -> mkForeign $ fmap Bytes.fromByteString . P.toWordBytes True
  Bytes_fromNats64le -> mkForeign $ fmap Bytes.fromByteString . P.toWordBytes False
  PrimitiveArray_read -> mkForeignExn $ \(a :: P.PrimArr, i :: Word64) ->
    checkBounds "PrimitiveArray.read" (P.isize a) i $
      Right <$> (P.unsafeThaw a >>= \m -> primRead m (fromIntegral i))
  -- Loops (unison-runtime/src/Unison/Runtime/Loop/README.md): each operation allocates a node
  Loop_scalar -> mkForeignVals \case
    [x] -> loopNode (G.Scalar x)
    vs -> loopArity "scalar" vs
  Loop_expand -> mkForeignVals \case
    [n] -> loopNode . G.Expand =<< dv n
    vs -> loopArity "expand" vs
  Loop_index -> mkForeignVals \case
    [n] -> loopNode . G.Index =<< dv n
    vs -> loopArity "index" vs
  -- a read holds its immutable array as a mutable one of the same bytes
  -- (no copy), as the shape cache and the aliasing checks compare arrays by
  -- identity with the arrays a sink writes
  Loop_read -> mkForeignVals \case
    [a, n] -> loopNode =<< (G.Read <$> (P.unsafeThaw =<< dv a) <*> dv n)
    vs -> loopArity "read" vs
  Loop_readBoxed -> mkForeignVals \case
    [a, n] -> loopNode =<< (G.ReadBoxed <$> dv a <*> dv n)
    vs -> loopArity "readBoxed" vs
  -- (the array held as a read holds its array)
  Loop_searchSorted -> mkForeignVals \case
    [a, n] -> loopNode =<< (G.Search <$> (P.unsafeThaw =<< dv a) <*> dv n)
    vs -> loopArity "searchSorted" vs
  Loop_map -> mkForeignVals \case
    [f, n] -> loopNode . G.Map f =<< dv n
    vs -> loopArity "map" vs
  Loop_zipWith -> mkForeignVals \case
    [f, a, b] -> loopNode =<< (G.ZipWith f <$> dv a <*> dv b)
    vs -> loopArity "zipWith" vs
  Loop_alignWith -> mkForeignVals \case
    [l, r, f, a, b] -> loopNode =<< (G.AlignWith l r f <$> dv a <*> dv b)
    vs -> loopArity "alignWith" vs
  -- (no longer a builtin: its constructor stays, so nothing is renumbered)
  Loop_zipExactWith -> mkForeignVals \_ -> throwIO (Panic "Loop.zipExactWith: not a builtin" Nothing)
  Loop_flatten -> mkForeignVals \case
    [n] -> loopNode . G.Flatten =<< dv n
    vs -> loopArity "flatten" vs
  Loop_parents -> mkForeignVals \case
    [n] -> loopNode . G.Parents =<< dv n
    vs -> loopArity "parents" vs
  -- (the marker is only in the type: the same node)
  Loop_capture -> mkForeignVals \case
    [n] -> pure (Right n)
    vs -> loopArity "capture" vs
  -- Loop.flatMap f l (its code is in Unison.Runtime.Builtin.Numeric): a
  -- node that stands for a slot's value, which f is applied to once, and
  -- then the node of the loop f gave under each slot of l
  Loop_internal_placeholder -> mkForeignVals \case
    [] -> loopNode G.Placeholder
    vs -> loopArity "internal.placeholder" vs
  Loop_internal_flatMap -> mkForeignVals \case
    [p, b, l] -> loopNode =<< (G.FlatMap <$> dv p <*> dv b <*> dv l)
    vs -> loopArity "internal.flatMap" vs
  Loop_somes -> mkForeignVals \case
    [a] -> loopNode =<< (G.Somes <$> dv a)
    vs -> loopArity "somes" vs
  Loop_filter -> mkForeignVals \case
    [p, n] -> loopNode . G.Filter p =<< dv n
    vs -> loopArity "filter" vs
  Loop_takeThrough -> mkForeignVals \case
    [p, n] -> loopNode . G.TakeThrough p =<< dv n
    vs -> loopArity "takeThrough" vs
  Loop_nats -> mkForeignVals \case
    [] -> loopNode G.Naturals
    vs -> loopArity "nats" vs
  Loop_scan -> mkForeignVals \case
    [z, f, n] -> loopNode . G.Scan z f =<< dv n
    vs -> loopArity "scan" vs
  Loop_scanLeft -> mkForeignVals \case
    [z, f, n] -> loopNode . G.ScanLeft z f =<< dv n
    vs -> loopArity "scanLeft" vs
  Loop_broadcast -> mkForeignVals \case
    [p, c] -> loopNode =<< (G.Broadcast <$> dv p <*> dv c)
    vs -> loopArity "broadcast" vs
  Loop_spread -> mkForeignVals \case
    [x, n] -> loopNode =<< (G.Spread <$> dv x <*> dv n)
    vs -> loopArity "spread" vs
  Loop_reduce -> mkForeignVals \case
    [z, f, n] -> loopNode . G.Reduce z f =<< dv n
    vs -> loopArity "reduce" vs
  Loop_foldLeft -> mkForeignVals \case
    [z, f, n] -> loopNode . G.FoldLeft z f =<< dv n
    vs -> loopArity "foldLeft" vs
  Loop_fold -> mkForeignVals \case
    [z, f, n] -> loopNode . G.Fold z f =<< dv n
    vs -> loopArity "fold" vs
  Loop_append -> mkForeignVals \case
    [a, b] -> loopNode =<< (G.Concat <$> dv a <*> dv b)
    vs -> loopArity "append" vs
  Loop_transduce -> mkForeignVals \case
    [z, f, n] -> loopNode . G.Transduce z f =<< dv n
    vs -> loopArity "transduce" vs
  Loop_unflatten -> mkForeignVals \case
    [l, x] -> loopNode =<< (G.Unflatten <$> dv l <*> dv x)
    vs -> loopArity "unflatten" vs
  Loop_Sink_partition -> mkForeignVals \case
    [k, a, n] -> loopNode =<< (G.Partition k <$> dv a <*> dv n)
    vs -> loopArity "Sink.partition" vs
  Loop_collectBoxed -> mkForeignVals \case
    [n] -> loopNode . G.CollectBoxed =<< dv n
    vs -> loopArity "collectBoxed" vs
  -- A sink is a node of the scalar space, as its outputs' results; its
  -- writes are nodes the run makes after every read.
  Loop_Sink_into -> mkForeignVals \case
    [a, off, n] -> loopNode =<< (G.Write <$> dv a <*> dv off <*> dv n)
    vs -> loopArity "Sink.into" vs
  Loop_Sink_scatterWith -> mkForeignVals \case
    [f, a, ix, n] -> loopNode =<< (G.Scatter f <$> dv a <*> dv ix <*> dv n)
    vs -> loopArity "Sink.scatterWith" vs
  Loop_Sink_collect -> mkForeignVals \case
    [new, n] -> loopNode . G.Collect new =<< dv n
    vs -> loopArity "Sink.collect" vs
  -- (the scalar's slot as an Optional: None for a gap)
  Loop_Sink_valueOptional -> mkForeignVals \case
    [n] -> loopNode . G.Optionally =<< dv n
    vs -> loopArity "Sink.valueOptional" vs
  Loop_Sink_pure -> mkForeignVals \case
    [x] -> loopNode (G.Scalar x)
    vs -> loopArity "Sink.pure" vs
  Loop_Sink_map -> mkForeignVals \case
    [f, n] -> loopNode . G.Map f =<< dv n
    vs -> loopArity "Sink.map" vs
  Loop_Sink_map2 -> mkForeignVals \case
    [f, a, b] -> loopNode =<< (G.ZipWith f <$> dv a <*> dv b)
    vs -> loopArity "Sink.map2" vs
  -- The generic run (Unison.Runtime.Loop), driven by Loop.run's code:
  -- start a run; step it with the last function's result, giving 0 when it
  -- has finished and otherwise the number of arguments of the function to
  -- apply next; the function and its arguments.
  -- the run's result, when the short way gets it without a step
  Loop_internal_fast -> mkForeignVals \case
    -- (the one IR runs every graph itself)
    [n]
      | LoopIR.mode /= LoopIR.Off -> Right . maybe noneVal someVal <$> (Loop.wholeDone =<< dv n)
      | otherwise -> pure (Right noneVal)
    vs -> loopArity "internal.fast" vs
  Loop_internal_start -> mkForeignVals \case
    [n] -> do
      ph <- Loop.start =<< dv n
      Right . BoxedVal . wrapBuiltin <$> newIORef ph
    vs -> loopArity "internal.start" vs
  Loop_internal_step -> mkForeignVals \case
    [r, v] -> do
      ref <- dv r
      ph <- readIORef ref
      writeIORef ref G.Broken
      Loop.resume ph v >>= \case
        Left e -> pure (Left e)
        Right ph' -> do
          writeIORef ref ph'
          pure . Right $ case ph' of
            G.Waiting _ args _ -> NatVal (fromIntegral (length args))
            _ -> NatVal 0
    vs -> loopArity "internal.step" vs
  Loop_internal_function -> mkForeignVals \case
    [r] ->
      (dv r >>= readIORef) >>= \case
        G.Waiting f _ _ -> pure (Right f)
        G.Finished x -> pure (Right x)
        _ -> throwIO $ Panic "Loop.internal.function: no function" Nothing
    vs -> loopArity "internal.function" vs
  Loop_internal_argument -> mkForeignVals \case
    [r, i] -> do
      j <- dv i
      (dv r >>= readIORef) >>= \case
        G.Waiting _ args _ | j < length args -> pure (Right (args !! j))
        _ -> throwIO $ Panic "Loop.internal.argument: no argument" Nothing
    vs -> loopArity "internal.argument" vs
  MutablePrimitiveArray_compress -> mkForeignVals \case
    [dst, d, m, mo, src, s, n] ->
      natResult $ Ops.compress "MutablePrimitiveArray.compress" <$> dv dst <*> dv d <*> dv m <*> dv mo <*> dv src <*> dv s <*> dv n
    vs -> primArity "compress" vs
  MutablePrimitiveArray_gather -> mkForeignVals \case
    [dst, d, src, s, sl, ix, io, n] ->
      unitResult $
        Ops.gather "MutablePrimitiveArray.gather" <$> dv dst <*> dv d <*> dv src <*> dv s <*> dv sl <*> dv ix <*> dv io <*> dv n
    vs -> primArity "gather" vs
  MutablePrimitiveArray_gatherOr -> mkForeignVals \case
    [def, dst, d, src, s, sl, ix, io, n] -> do
      k <- P.kind =<< dv dst
      unitResult $
        Ops.gatherOr "MutablePrimitiveArray.gatherOr" (primWord k def)
          <$> dv dst
          <*> dv d
          <*> dv src
          <*> dv s
          <*> dv sl
          <*> dv ix
          <*> dv io
          <*> dv n
    vs -> primArity "gatherOr" vs
  MutablePrimitiveArray_Bits_indices -> mkForeignVals \case
    [dst, d, m, mo, n] ->
      natResult $ Ops.bitsIndices "MutablePrimitiveArray.Bits.indices" <$> dv dst <*> dv d <*> dv m <*> dv mo <*> dv n
    vs -> primArity "Bits.indices" vs
  MutablePrimitiveArray_Nats_range -> mkForeignVals \case
    [dst, d, start, step, n] ->
      unitResult $ Ops.natsRange "MutablePrimitiveArray.Nats.range" <$> dv dst <*> dv d <*> dv start <*> dv step <*> dv n
    vs -> primArity "Nats.range" vs
  MutablePrimitiveArray_Floats_matrixMultiply -> mkForeignVals \case
    [c, co, a, ao, b, bo, m, k, n] ->
      unitResult $
        Ops.matrixMultiply "MutablePrimitiveArray.Floats.matrixMultiply"
          <$> ((,) <$> dv c <*> dv co)
          <*> ((,) <$> dv a <*> dv ao)
          <*> ((,) <$> dv b <*> dv bo)
          <*> ((,,) <$> dv m <*> dv k <*> dv n)
    vs -> primArity "Floats.matrixMultiply" vs
  MutablePrimitiveArray_Floats_sort -> primSortForeign "MutablePrimitiveArray.Floats.sort" Ops.Sort
  MutablePrimitiveArray_Floats_sort_descending -> primSortForeign "MutablePrimitiveArray.Floats.sort.descending" Ops.SortDescending
  MutablePrimitiveArray_Floats_sort_indices -> primSortForeign "MutablePrimitiveArray.Floats.sort.indices" Ops.SortIndices
  MutablePrimitiveArray_Floats_sort_descending_indices -> primSortForeign "MutablePrimitiveArray.Floats.sort.descending.indices" Ops.SortDescendingIndices
  MutablePrimitiveArray_Floats_min_index -> primSortForeign "MutablePrimitiveArray.Floats.min.index" Ops.MinIndex
  MutablePrimitiveArray_Floats_max_index -> primSortForeign "MutablePrimitiveArray.Floats.max.index" Ops.MaxIndex
  MutablePrimitiveArray_Floats_search_indices -> primSortForeign "MutablePrimitiveArray.Floats.search.indices" Ops.SearchIndices
  MutablePrimitiveArray_Floats_smallest_indices -> primSortForeign "MutablePrimitiveArray.Floats.smallest.indices" Ops.SmallestIndices
  MutablePrimitiveArray_Floats_largest_indices -> primSortForeign "MutablePrimitiveArray.Floats.largest.indices" Ops.LargestIndices
  MutablePrimitiveArray_Ints_sort -> primSortForeign "MutablePrimitiveArray.Ints.sort" Ops.Sort
  MutablePrimitiveArray_Ints_sort_descending -> primSortForeign "MutablePrimitiveArray.Ints.sort.descending" Ops.SortDescending
  MutablePrimitiveArray_Ints_sort_indices -> primSortForeign "MutablePrimitiveArray.Ints.sort.indices" Ops.SortIndices
  MutablePrimitiveArray_Ints_sort_descending_indices -> primSortForeign "MutablePrimitiveArray.Ints.sort.descending.indices" Ops.SortDescendingIndices
  MutablePrimitiveArray_Ints_min_index -> primSortForeign "MutablePrimitiveArray.Ints.min.index" Ops.MinIndex
  MutablePrimitiveArray_Ints_max_index -> primSortForeign "MutablePrimitiveArray.Ints.max.index" Ops.MaxIndex
  MutablePrimitiveArray_Ints_search_indices -> primSortForeign "MutablePrimitiveArray.Ints.search.indices" Ops.SearchIndices
  MutablePrimitiveArray_Ints_smallest_indices -> primSortForeign "MutablePrimitiveArray.Ints.smallest.indices" Ops.SmallestIndices
  MutablePrimitiveArray_Ints_largest_indices -> primSortForeign "MutablePrimitiveArray.Ints.largest.indices" Ops.LargestIndices
  MutablePrimitiveArray_Nats_sort -> primSortForeign "MutablePrimitiveArray.Nats.sort" Ops.Sort
  MutablePrimitiveArray_Nats_sort_descending -> primSortForeign "MutablePrimitiveArray.Nats.sort.descending" Ops.SortDescending
  MutablePrimitiveArray_Nats_sort_indices -> primSortForeign "MutablePrimitiveArray.Nats.sort.indices" Ops.SortIndices
  MutablePrimitiveArray_Nats_sort_descending_indices -> primSortForeign "MutablePrimitiveArray.Nats.sort.descending.indices" Ops.SortDescendingIndices
  MutablePrimitiveArray_Nats_min_index -> primSortForeign "MutablePrimitiveArray.Nats.min.index" Ops.MinIndex
  MutablePrimitiveArray_Nats_max_index -> primSortForeign "MutablePrimitiveArray.Nats.max.index" Ops.MaxIndex
  MutablePrimitiveArray_Nats_search_indices -> primSortForeign "MutablePrimitiveArray.Nats.search.indices" Ops.SearchIndices
  MutablePrimitiveArray_Nats_smallest_indices -> primSortForeign "MutablePrimitiveArray.Nats.smallest.indices" Ops.SmallestIndices
  MutablePrimitiveArray_Nats_largest_indices -> primSortForeign "MutablePrimitiveArray.Nats.largest.indices" Ops.LargestIndices
  MutablePrimitiveArray_Bits_sort -> primSortForeign "MutablePrimitiveArray.Bits.sort" Ops.Sort
  MutablePrimitiveArray_Bits_sort_descending -> primSortForeign "MutablePrimitiveArray.Bits.sort.descending" Ops.SortDescending
  MutablePrimitiveArray_Bits_sort_indices -> primSortForeign "MutablePrimitiveArray.Bits.sort.indices" Ops.SortIndices
  MutablePrimitiveArray_Bits_sort_descending_indices -> primSortForeign "MutablePrimitiveArray.Bits.sort.descending.indices" Ops.SortDescendingIndices
  MutablePrimitiveArray_Bits_min_index -> primSortForeign "MutablePrimitiveArray.Bits.min.index" Ops.MinIndex
  MutablePrimitiveArray_Bits_max_index -> primSortForeign "MutablePrimitiveArray.Bits.max.index" Ops.MaxIndex
  MutablePrimitiveArray_Bits_search_indices -> primSortForeign "MutablePrimitiveArray.Bits.search.indices" Ops.SearchIndices
  MutablePrimitiveArray_Bits_smallest_indices -> primSortForeign "MutablePrimitiveArray.Bits.smallest.indices" Ops.SmallestIndices
  MutablePrimitiveArray_Bits_largest_indices -> primSortForeign "MutablePrimitiveArray.Bits.largest.indices" Ops.LargestIndices
  FFI_getDLLSym -> mkForeignExn $ \(dll, sym, spec) ->
    let name = getDLLPath dll ++ "$" ++ sym
        n = length $ ffArgs spec
     in catchLoad name do
          df <- loadForeign dll spec sym
          let dummyRef = Builtin . TS.pack $ cName df
              dummyCix = CIx dummyRef maxBound 0
              comb = LamI (n + 1) (n + 2) (Ins DLLCall . Yield $ VArg1 0) noNativeCell
          evaluate $ PApV dummyCix comb [encodeVal df]
  FFI_getDLLSymPtr -> mkForeignExn $ \(dll, sym, spec :: FFSpec) ->
    let name = getDLLPath dll ++ "$" ++ sym
     in catchLoad name $ evaluate =<< loadForeign dll spec sym
  Bytes_read -> mkForeignExn . wrapOOB "Bytes.read" $ Bytes.at
  Bytes_read16be ->
    mkForeignExn . wrapOOB "Bytes.read16be" $ Bytes.index16be
  Bytes_read16le ->
    mkForeignExn . wrapOOB "Bytes.read16le" $ Bytes.index16le
  Bytes_read32be ->
    mkForeignExn . wrapOOB "Bytes.read32be" $ Bytes.index32be
  Bytes_read32le ->
    mkForeignExn . wrapOOB "Bytes.read32le" $ Bytes.index32le
  Bytes_read64be ->
    mkForeignExn . wrapOOB "Bytes.read64be" $ Bytes.index64be
  Bytes_read64le ->
    mkForeignExn . wrapOOB "Bytes.read64le" $ Bytes.index64le
  -- pointer functions
  FFI_Ptr_Int8_allocate -> mkForeign $ allocPtr @Int8
  FFI_Ptr_Int16_allocate -> mkForeign $ allocPtr @Int16
  FFI_Ptr_Int32_allocate -> mkForeign $ allocPtr @Int32
  FFI_Ptr_Int_allocate -> mkForeign $ allocPtr @Int64
  FFI_Ptr_Nat8_allocate -> mkForeign $ allocPtr @Word8
  FFI_Ptr_Nat16_allocate -> mkForeign $ allocPtr @Word16
  FFI_Ptr_Nat32_allocate -> mkForeign $ allocPtr @Word32
  FFI_Ptr_Nat_allocate -> mkForeign $ allocPtr @Word64
  FFI_Ptr_Float32_allocate -> mkForeign $ allocPtr @Float
  FFI_Ptr_Float_allocate -> mkForeign $ allocPtr @Double
  FFI_Ptr_Int8_get -> mkForeign $ Mem.peek @Int8
  FFI_Ptr_Int16_get -> mkForeign $ Mem.peek @Int16
  FFI_Ptr_Int32_get -> mkForeign $ Mem.peek @Int32
  FFI_Ptr_Int_get -> mkForeign $ Mem.peek @Int64
  FFI_Ptr_Nat8_get -> mkForeign $ Mem.peek @Word8
  FFI_Ptr_Nat16_get -> mkForeign $ Mem.peek @Word16
  FFI_Ptr_Nat32_get -> mkForeign $ Mem.peek @Word32
  FFI_Ptr_Nat_get -> mkForeign $ Mem.peek @Word64
  FFI_Ptr_Float32_get -> mkForeign $ Mem.peek @Float
  FFI_Ptr_Float_get -> mkForeign $ Mem.peek @Double
  FFI_Ptr_Int8_getAt -> mkForeign $ peekAt @Int8
  FFI_Ptr_Int16_getAt -> mkForeign $ peekAt @Int16
  FFI_Ptr_Int32_getAt -> mkForeign $ peekAt @Int32
  FFI_Ptr_Int_getAt -> mkForeign $ peekAt @Int64
  FFI_Ptr_Nat8_getAt -> mkForeign $ peekAt @Word8
  FFI_Ptr_Nat16_getAt -> mkForeign $ peekAt @Word16
  FFI_Ptr_Nat32_getAt -> mkForeign $ peekAt @Word32
  FFI_Ptr_Nat_getAt -> mkForeign $ peekAt @Word64
  FFI_Ptr_Float32_getAt -> mkForeign $ peekAt @Float
  FFI_Ptr_Float_getAt -> mkForeign $ peekAt @Double
  FFI_Ptr_Int8_set -> mkForeign . uncurry $ Mem.poke @Int8
  FFI_Ptr_Int16_set -> mkForeign . uncurry $ Mem.poke @Int16
  FFI_Ptr_Int32_set -> mkForeign . uncurry $ Mem.poke @Int32
  FFI_Ptr_Int_set -> mkForeign . uncurry $ Mem.poke @Int64
  FFI_Ptr_Nat8_set -> mkForeign . uncurry $ Mem.poke @Word8
  FFI_Ptr_Nat16_set -> mkForeign . uncurry $ Mem.poke @Word16
  FFI_Ptr_Nat32_set -> mkForeign . uncurry $ Mem.poke @Word32
  FFI_Ptr_Nat_set -> mkForeign . uncurry $ Mem.poke @Word64
  FFI_Ptr_Float32_set -> mkForeign . uncurry $ Mem.poke @Float
  FFI_Ptr_Float_set -> mkForeign . uncurry $ Mem.poke @Double
  FFI_Ptr_Int8_setAt -> mkForeign $ pokeAt @Int8
  FFI_Ptr_Int16_setAt -> mkForeign $ pokeAt @Int16
  FFI_Ptr_Int32_setAt -> mkForeign $ pokeAt @Int32
  FFI_Ptr_Int_setAt -> mkForeign $ pokeAt @Int64
  FFI_Ptr_Nat8_setAt -> mkForeign $ pokeAt @Word8
  FFI_Ptr_Nat16_setAt -> mkForeign $ pokeAt @Word16
  FFI_Ptr_Nat32_setAt -> mkForeign $ pokeAt @Word32
  FFI_Ptr_Nat_setAt -> mkForeign $ pokeAt @Word64
  FFI_Ptr_Float32_setAt -> mkForeign $ pokeAt @Float
  FFI_Ptr_Float_setAt -> mkForeign $ pokeAt @Double
  FFI_Ptr_Ptr_allocate -> mkForeign $ allocPtr @(Ptr ())
  FFI_Ptr_Ptr_get -> mkForeign $ Mem.peek @(Ptr ())
  FFI_Ptr_Ptr_set -> mkForeign . uncurry $ Mem.poke @(Ptr ())
  FFI_Ptr_Ptr_getAt -> mkForeign $ peekAt @(Ptr ())
  FFI_Ptr_Ptr_setAt -> mkForeign $ pokeAt @(Ptr ())
  FFI_Ptr_free -> mkForeign $ Mem.free @()
  FFI_Ptr_null -> mkForeign $ \() -> pure (nullPtr @())
  PinnedByteArray_contents -> mkForeignExn $ \case
    PinnedOut b -> pure (Right (bAddr b))
    PinnedHeap ba ->
      -- The type says pinned, but at run time a PinnedByteArray and a
      -- MutableByteArray are the same object, so code that bypassed the
      -- typechecker can pass an unpinned one, whose address the collector
      -- would move out from under the Ptr.
      -- (strictly: GHC 9.10's primop, like the JIT's C copy in
      -- jit_builtins_arrays.c, counts only arrays made pinned, not merely large)
      if PA.isMutableByteArrayPinned ba
        then Right <$> evaluate (PA.mutableByteArrayContents ba)
        else pure . Left $ F.Failure Ty.arrayFailureRef "PinnedByteArray.contents: the array is not pinned" unitValue
  FFI_ForeignPtr_new_foreign -> mkForeign \(fin0, ptr) ->
    let fin | CDynFunc _ _ f _ <- fin0 = castFunPtr f
     in FgnPtr.newForeignPtr @() fin ptr
  FFI_ForeignPtr_addCFinalizer -> mkForeign \(fin0, fptr) ->
    let fin | CDynFunc _ _ f _ <- fin0 = castFunPtr f
     in FgnPtr.addForeignPtrFinalizer @() fin fptr
  FFI_ForeignPtr_unsafeContents -> mkForeign \fptr ->
    evaluate $ FgnPtr.unsafeForeignPtrToPtr @() fptr
  FFI_ForeignPtr_Int8_allocate -> mkForeign $ allocForeignPtr @Int8
  FFI_ForeignPtr_Int16_allocate -> mkForeign $ allocForeignPtr @Int16
  FFI_ForeignPtr_Int32_allocate -> mkForeign $ allocForeignPtr @Int32
  FFI_ForeignPtr_Int_allocate -> mkForeign $ allocForeignPtr @Int64
  FFI_ForeignPtr_Nat8_allocate -> mkForeign $ allocForeignPtr @Word8
  FFI_ForeignPtr_Nat16_allocate -> mkForeign $ allocForeignPtr @Word16
  FFI_ForeignPtr_Nat32_allocate -> mkForeign $ allocForeignPtr @Word32
  FFI_ForeignPtr_Nat_allocate -> mkForeign $ allocForeignPtr @Word64
  FFI_ForeignPtr_Float32_allocate -> mkForeign $ allocForeignPtr @Float
  FFI_ForeignPtr_Float_allocate -> mkForeign $ allocForeignPtr @Double
  FFI_ForeignPtr_Ptr_allocate -> mkForeign $ allocForeignPtr @(Ptr ())
  where
    wrapOOB ::
      (Integral n) =>
      Text ->
      (Int -> Bytes.Bytes -> Maybe n) ->
      (Word64, Bytes.Bytes) ->
      IO (Either Failure Word64)
    wrapOOB nm f = \p@(i, bs) -> case f (fromIntegral i) bs of
      Nothing ->
        evaluate
          . Left
          . F.Failure Ty.outOfBoundsRef msg
          . BoxedVal
          $ encodeAny p
        where
          msg = nm <> ": index out of bounds"
      Just r -> evaluate . Right $ fromIntegral r
    {-# INLINE wrapOOB #-}

    forceListSpine xs = foldl (\u x -> x `seq` u) xs xs
    chop = reverse . dropWhile isPathSeparator . reverse

    hostPreference :: Maybe Util.Text.Text -> SYS.HostPreference
    hostPreference Nothing = SYS.HostAny
    hostPreference (Just host) = SYS.Host $ Util.Text.unpack host

    mx :: Word64
    mx = fromIntegral (maxBound :: Int)

    customDelay :: Word64 -> IO ()
    customDelay n
      | n < mx = threadDelay (fromIntegral n)
      | otherwise = threadDelay maxBound >> customDelay (n - mx)

    exitDecode ExitSuccess = 0
    exitDecode (ExitFailure n) = n

    catchAll :: (MonadCatch m, MonadIO m, NFData a) => m a -> m (Either Util.Text.Text a)
    catchAll e = do
      e <- Exception.tryAnyDeep e
      pure $ case e of
        Left se -> Left (Util.Text.pack (show se))
        Right a -> Right a

    catchLoad :: String -> IO a -> IO (Either Failure a)
    catchLoad name act = fmap Right act `catch` io `catch` prep
      where
        io :: IOException -> IO (Either (F.Failure Val) a)
        io ex =
          pure . Left $
            F.Failure Ty.ioFailureRef (pack $ show ex) unitValue

        prep :: PrepException -> IO (Either (F.Failure Val) a)
        prep BadVoid =
          pure . Left $ F.Failure Ty.miscFailureRef vmsg unitValue
        prep BadInit =
          pure . Left $ F.Failure Ty.miscFailureRef imsg unitValue
        prep BadResult =
          pure . Left $ F.Failure Ty.miscFailureRef rmsg unitValue
        prep (BadFixedArgs count total) =
          pure . Left $
            F.Failure
              Ty.miscFailureRef
              ( "bad FFI signature for `"
                  <> pack name
                  <> "`: variadic fixed-argument count "
                  <> pack (show count)
                  <> " must be between 1 and the total argument count ("
                  <> pack (show total)
                  <> ") and fit in a C unsigned int"
              )
              unitValue
        prep (BadVariadicArg index ty) =
          pure . Left $
            F.Failure
              Ty.miscFailureRef
              ( "bad FFI signature for `"
                  <> pack name
                  <> "`: variadic argument "
                  <> pack (show index)
                  <> " ("
                  <> pack (show ty)
                  <> ") requires C default argument promotion; use double or an int-sized integer type"
              )
              unitValue

        vmsg =
          "bad FFI signature for `"
            <> pack name
            <> "`: cannot combine void with other arguments"

        imsg =
          "FFI interface initialization failed for `"
            <> pack name
            <> "`: unknown internal failure"

        rmsg =
          "FFI interface initialization failed for `"
            <> pack name
            <> "`: array results are currently unsupported"

-- pointer function implementations

-- allocate memory for the given number of elements
allocPtr :: forall a. (Mem.Storable a) => Word64 -> IO (Ptr a)
allocPtr elemCount = Mem.mallocBytes byteCount
  where
    byteCount = fromIntegral elemCount * Mem.sizeOf (undefined :: a)

allocForeignPtr ::
  (Mem.Storable a) => Word64 -> IO (FgnPtr.ForeignPtr a)
allocForeignPtr elemCount =
  FgnPtr.mallocForeignPtrArray (fromIntegral elemCount)

peekAt :: forall a. (Mem.Storable a) => (Ptr a, Word64) -> IO a
peekAt (ptr, off) = Mem.peekElemOff ptr $ fromIntegral off

pokeAt :: forall a. (Mem.Storable a) => (Ptr a, Word64, a) -> IO ()
pokeAt (ptr, off, x) = Mem.pokeElemOff ptr (fromIntegral off) x

{-# INLINE mkHashAlgorithm #-}
mkHashAlgorithm :: forall alg. (Hash.HashAlgorithm alg) => TS.Text -> alg -> Args -> Stack -> IO (Bool, Stack)
mkHashAlgorithm txt alg =
  let algoRef = Builtin ("crypto.HashAlgorithm." <> txt)
   in mkForeign $ \() -> pure (HashAlgorithm algoRef alg)

-- | mkForeign is the most basic helper for implementing a Unison foreign function.
--   It takes a function from Unison arguments (decoded from the stack) to an IO result,
--   writes the result back to the stack, and returns a tuple indicating whether an exception occurred (always False here).
{-# INLINE mkForeign #-}
mkForeign :: (ForeignConvention a, ForeignConvention b) => (a -> IO b) -> Args -> Stack -> IO (Bool, Stack)
mkForeign !f !args !stk = do
  r <- f =<< readsAt stk args
  stk <- bump stk
  (False, stk) <$ writeBack stk r

-- | mkForeignIOF is like mkForeign, but it wraps the IO action in exception handling for IOExceptions.
--   If an IOException occurs, it returns a Failure value; otherwise, it returns the result.
--   This is useful for foreign functions that may throw IOExceptions, and you want to propagate those as Unison failures.
{-# INLINE mkForeignIOF #-}
mkForeignIOF ::
  (ForeignConvention a, ForeignConvention r) =>
  (a -> IO r) ->
  Args ->
  Stack ->
  IO (Bool, Stack)
mkForeignIOF f = mkForeign $ \a -> tryIOE (f a)
  where
    tryIOE :: IO a -> IO (Either (F.Failure Val) a)
    tryIOE = fmap handleIOE . UnliftIO.try
    handleIOE :: Either IOException a -> Either (F.Failure Val) a
    handleIOE (Left e) = Left $ F.Failure Ty.ioFailureRef (Util.Text.pack (show e)) unitValue
    handleIOE (Right a) = Right a

-- | mkForeignExn is for foreign functions that may return either a failure or a result (as an Either).
--   If the function returns a Left (failure), it writes the failure to the stack and returns (True, stack).
--   If it returns a Right (result), it writes the result and returns (False, stack).
--   This is for functions that have their own error reporting, not just IOExceptions.
{-# INLINE mkForeignExn #-}
mkForeignExn ::
  (ForeignConvention a, ForeignConvention e, ForeignConvention r) =>
  (a -> IO (Either (F.Failure e) r)) ->
  Args ->
  Stack ->
  IO (Bool, Stack)
mkForeignExn f args stk =
  readsAt stk args >>= f >>= \case
    Left e -> do
      stk <- bump stk
      (True, stk) <$ writeBack stk e
    Right r -> do
      stk <- bump stk
      (False, stk) <$ writeBack stk r

-- | This is a simple wrapper for `mkForeignExn` that adds `IOException`
--   handling to the provided function.
mkForeignIOExn ::
  (ForeignConvention a, ForeignConvention r) =>
  (a -> IO r) ->
  Args ->
  Stack ->
  IO (Bool, Stack)
mkForeignIOExn f = mkForeignExn $ tryIOE . f
  where
    tryIOE :: IO a -> IO (Either (F.Failure Val) a)
    tryIOE = fmap handleIOE . UnliftIO.try
    handleIOE :: Either IOException a -> Either (F.Failure Val) a
    handleIOE (Left e) = Left $ F.Failure Ty.ioFailureRef (Util.Text.pack (show e)) unitValue
    handleIOE (Right a) = Right a

-- | mkForeignTls is for foreign functions that may throw TLS-specific exceptions or IOExceptions.
--   It wraps the IO action in two layers of exception handling: first for TLS exceptions, then for IOExceptions.
--   If an exception occurs, it returns a Failure value with the appropriate type (ioFailureRef or tlsFailureRef).
--   Otherwise, it returns the result.
{-# INLINE mkForeignTls #-}
mkForeignTls ::
  forall a r.
  (ForeignConvention a, ForeignConvention r) =>
  (a -> IO r) ->
  Args ->
  Stack ->
  IO (Bool, Stack)
mkForeignTls f = mkForeign $ \a -> fmap flatten (tryIO2 (tryIO1 (f a)))
  where
    tryIO1 :: IO r -> IO (Either TLS.TLSException r)
    tryIO1 = UnliftIO.try
    tryIO2 :: IO (Either TLS.TLSException r) -> IO (Either IOException (Either TLS.TLSException r))
    tryIO2 = UnliftIO.try
    flatten :: Either IOException (Either TLS.TLSException r) -> Either ((F.Failure Val)) r
    flatten (Left e) = Left (F.Failure Ty.ioFailureRef (Util.Text.pack (show e)) unitValue)
    flatten (Right (Left e)) = Left (F.Failure Ty.tlsFailureRef (Util.Text.pack (show e)) unitValue)
    flatten (Right (Right a)) = Right a

-- | mkForeignTlsE is like mkForeignTls, but for functions that may return an Either Failure r,
--   in addition to possibly throwing TLS or IO exceptions.
--   It flattens all three error sources (IO, TLS, and custom Failure) into a single Either Failure r.
{-# INLINE mkForeignTlsE #-}
mkForeignTlsE ::
  forall a r.
  (ForeignConvention a, ForeignConvention r) =>
  (a -> IO (Either Failure r)) ->
  Args ->
  Stack ->
  IO (Bool, Stack)
mkForeignTlsE f = mkForeign $ \a -> fmap flatten (tryIO2 (tryIO1 (f a)))
  where
    tryIO1 :: IO (Either Failure r) -> IO (Either TLS.TLSException (Either Failure r))
    tryIO1 = UnliftIO.try
    tryIO2 :: IO (Either TLS.TLSException (Either Failure r)) -> IO (Either IOException (Either TLS.TLSException (Either Failure r)))
    tryIO2 = UnliftIO.try
    flatten :: Either IOException (Either TLS.TLSException (Either Failure r)) -> Either Failure r
    flatten (Left e) = Left (F.Failure Ty.ioFailureRef (Util.Text.pack (show e)) unitValue)
    flatten (Right (Left e)) = Left (F.Failure Ty.tlsFailureRef (Util.Text.pack (show e)) unitValue)
    flatten (Right (Right (Left e))) = Left e
    flatten (Right (Right (Right a))) = Right a

{-# INLINE unsafeSTMToIO #-}
unsafeSTMToIO :: STM.STM a -> IO a
unsafeSTMToIO (STM.STM m) = IO m

signEd25519Wrapper ::
  (Bytes.Bytes, Bytes.Bytes, Bytes.Bytes) -> Either Failure Bytes.Bytes
signEd25519Wrapper (secret0, public0, msg0) = case validated of
  CryptoFailed err ->
    Left (F.Failure Ty.cryptoFailureRef (errMsg err) unitValue)
  CryptoPassed (secret, public) ->
    Right . Bytes.fromArray $ Ed25519.sign secret public msg
  where
    msg = Bytes.toArray msg0 :: ByteString
    validated =
      (,)
        <$> Ed25519.secretKey (Bytes.toArray secret0 :: ByteString)
        <*> Ed25519.publicKey (Bytes.toArray public0 :: ByteString)

    errMsg CryptoError_PublicKeySizeInvalid =
      "ed25519: Public key size invalid"
    errMsg CryptoError_SecretKeySizeInvalid =
      "ed25519: Secret key size invalid"
    errMsg CryptoError_SecretKeyStructureInvalid =
      "ed25519: Secret key structure invalid"
    errMsg _ = "ed25519: unexpected error"

verifyEd25519Wrapper ::
  (Bytes.Bytes, Bytes.Bytes, Bytes.Bytes) -> Either Failure Bool
verifyEd25519Wrapper (public0, msg0, sig0) = case validated of
  CryptoFailed err ->
    Left $ F.Failure Ty.cryptoFailureRef (errMsg err) unitValue
  CryptoPassed (public, sig) ->
    Right $ Ed25519.verify public msg sig
  where
    msg = Bytes.toArray msg0 :: ByteString
    validated =
      (,)
        <$> Ed25519.publicKey (Bytes.toArray public0 :: ByteString)
        <*> Ed25519.signature (Bytes.toArray sig0 :: ByteString)

    errMsg CryptoError_PublicKeySizeInvalid =
      "ed25519: Public key size invalid"
    errMsg CryptoError_SecretKeySizeInvalid =
      "ed25519: Secret key size invalid"
    errMsg CryptoError_SecretKeyStructureInvalid =
      "ed25519: Secret key structure invalid"
    errMsg _ = "ed25519: unexpected error"

deriveP256PublicKeyWrapper ::
  Bytes.Bytes -> Either Failure Bytes.Bytes
deriveP256PublicKeyWrapper private0 =
  bimapFailure "p256" $
    Bytes.fromByteString <$> P256.derivePublicKey (Bytes.toArray private0 :: ByteString)

signP256Sha256Wrapper ::
  (Bytes.Bytes, Bytes.Bytes) -> Either Failure Bytes.Bytes
signP256Sha256Wrapper (private0, msg0) =
  bimapFailure "p256" $
    Bytes.fromByteString
      <$> P256.signSha256
        (Bytes.toArray private0 :: ByteString)
        (Bytes.toArray msg0 :: ByteString)

verifyP256Sha256Wrapper ::
  (Bytes.Bytes, Bytes.Bytes, Bytes.Bytes) -> Either Failure Bool
verifyP256Sha256Wrapper (public0, msg0, sig0) =
  bimapFailure "p256" $
    P256.verifySha256
      (Bytes.toArray public0 :: ByteString)
      (Bytes.toArray msg0 :: ByteString)
      (Bytes.toArray sig0 :: ByteString)

signRsaWrapper ::
  (Bytes.Bytes, Bytes.Bytes) -> Either Failure Bytes.Bytes
signRsaWrapper (secret0, msg0) = case validated of
  Left err ->
    Left (F.Failure Ty.cryptoFailureRef err unitValue)
  Right secret ->
    case RSA.sign Nothing (Just Hash.SHA256) secret msg of
      Left err -> Left (F.Failure Ty.cryptoFailureRef (Rsa.rsaErrorToText err) unitValue)
      Right signature -> Right $ Bytes.fromByteString signature
  where
    msg = Bytes.toArray msg0 :: ByteString
    validated = Rsa.parseRsaPrivateKey (Bytes.toArray secret0 :: ByteString)

verifyRsaWrapper ::
  (Bytes.Bytes, Bytes.Bytes, Bytes.Bytes) -> Either Failure Bool
verifyRsaWrapper (public0, msg0, sig0) = case validated of
  Left err ->
    Left $ F.Failure Ty.cryptoFailureRef err unitValue
  Right public ->
    Right $ RSA.verify (Just Hash.SHA256) public msg sig
  where
    msg = Bytes.toArray msg0 :: ByteString
    sig = Bytes.toArray sig0 :: ByteString
    validated = Rsa.parseRsaPublicKey (Bytes.toArray public0 :: ByteString)

bimapFailure :: Text -> Either Text a -> Either Failure a
bimapFailure _ = \case
  Left err -> Left (F.Failure Ty.cryptoFailureRef err unitValue)
  Right value -> Right value

-- | Hash a password with Argon2id using the provided options and salt.
-- Takes: (memory KiB, iterations, parallelism, outputLen, password, salt)
-- Returns: Raw hash bytes or failure
argon2HashRawWrapper ::
  (Word64, Word64, Word64, Word64, Bytes.Bytes, Bytes.Bytes) -> Either Failure Bytes.Bytes
argon2HashRawWrapper (memory, iterations, parallelism, outputLen, password0, salt0) =
  case Argon2.hash opts password salt (fromIntegral outputLen) of
    CryptoFailed err ->
      Left $ F.Failure Ty.cryptoFailureRef (argon2ErrMsg err) unitValue
    CryptoPassed hashBytes ->
      Right $ Bytes.fromArray (hashBytes :: ByteString)
  where
    password = Bytes.toArray password0 :: ByteString
    salt = Bytes.toArray salt0 :: ByteString
    opts =
      Argon2.Options
        { Argon2.iterations = fromIntegral iterations,
          Argon2.memory = fromIntegral memory,
          Argon2.parallelism = fromIntegral parallelism,
          Argon2.variant = Argon2.Argon2id,
          Argon2.version = Argon2.Version13
        }

-- | Verify a password against a raw Argon2id hash.
-- Takes: (memory KiB, iterations, parallelism, password, salt, expectedHash)
-- Returns: Right True if password matches, Right False if mismatch, Left Failure on error
argon2VerifyRawWrapper ::
  (Word64, Word64, Word64, Bytes.Bytes, Bytes.Bytes, Bytes.Bytes) ->
  Either Failure Bool
argon2VerifyRawWrapper (memory, iterations, parallelism, password0, salt0, expectedHash0) =
  case Argon2.hash opts password salt hashLen of
    CryptoFailed err -> Left (F.Failure Ty.cryptoFailureRef (argon2ErrMsg err) unitValue)
    CryptoPassed computedHash ->
      Right (BA.constEq (computedHash :: ByteString) expectedHash)
  where
    password = Bytes.toArray password0 :: ByteString
    salt = Bytes.toArray salt0 :: ByteString
    expectedHash = Bytes.toArray expectedHash0 :: ByteString
    hashLen = BA.length expectedHash
    opts =
      Argon2.Options
        { Argon2.iterations = fromIntegral iterations,
          Argon2.memory = fromIntegral memory,
          Argon2.parallelism = fromIntegral parallelism,
          Argon2.variant = Argon2.Argon2id,
          Argon2.version = Argon2.Version13
        }

-- | Convert CryptoError to human-readable error message
argon2ErrMsg :: CryptoError -> Util.Text.Text
argon2ErrMsg err =
  Util.Text.pack $
    "argon2: " ++ case err of
      CryptoError_KeySizeInvalid -> "invalid key size"
      CryptoError_IvSizeInvalid -> "invalid IV size"
      CryptoError_SeedSizeInvalid -> "invalid seed size"
      CryptoError_AEADModeNotSupported -> "AEAD mode not supported"
      CryptoError_SecretKeySizeInvalid -> "invalid secret key size"
      CryptoError_SecretKeyStructureInvalid -> "invalid secret key structure"
      CryptoError_PublicKeySizeInvalid -> "invalid public key size"
      CryptoError_SharedSecretSizeInvalid -> "invalid shared secret size"
      CryptoError_EcScalarOutOfBounds -> "EC scalar out of bounds"
      CryptoError_PointSizeInvalid -> "invalid point size"
      CryptoError_PointFormatInvalid -> "invalid point format"
      CryptoError_PointFormatUnsupported -> "unsupported point format"
      CryptoError_PointCoordinatesInvalid -> "invalid point coordinates"
      CryptoError_ScalarMultiplicationInvalid -> "invalid scalar multiplication"
      CryptoError_MacKeyInvalid -> "invalid MAC key"
      CryptoError_AuthenticationTagSizeInvalid -> "invalid authentication tag size"
      CryptoError_PrimeSizeInvalid -> "invalid prime size"
      CryptoError_SaltTooSmall -> "salt too short (minimum 8 bytes)"
      CryptoError_OutputLengthTooSmall -> "output length too small"
      CryptoError_OutputLengthTooBig -> "output length too big"

type Failure = F.Failure Val

checkBounds :: Text -> Int -> Word64 -> IO (Either Failure b) -> IO (Either Failure b)
checkBounds name l w act
  | w < fromIntegral l = act
  | otherwise = pure $ Left err
  where
    msg = name <> ": array index out of bounds"
    err = F.Failure Ty.arrayFailureRef msg (natValue w)

-- Checks that the `len` elements (or bytes) from `off` lie within an array of
-- `l` elements, without adding the two: `off + len` is a Word64 sum that wraps
-- for an offset near 2^64, and a check of the wrapped sum alone let such an
-- offset through, to be used as a negative Int by the copy (2026-10-24).
checkRange :: Text -> Int -> Word64 -> Word64 -> IO (Either Failure b) -> IO (Either Failure b)
checkRange name l off len act
  | off <= size && len <= size - off = act
  | otherwise = pure $ Left err
  where
    size = fromIntegral l :: Word64
    msg = name <> ": array index out of bounds"
    err = F.Failure Ty.arrayFailureRef msg (natValue off)

-- Performs a bounds check on a byte array. Strategy is as follows:
--
--   isz = signed array size-in-bytes
--   off = unsigned byte offset into the array
--   esz = unsigned number of bytes to be read
--
--   1. Turn the signed size-in-bytes of the array unsigned
--   2. Add the offset to the to-be-read number to get the maximum size needed
--   3. Check that the actual array size is at least as big as the needed size
--   4. Check that the offset is less than the size
--
-- Step 4 ensures that step 3 has not overflowed. Since an actual array size can
-- only be 63 bits (since it is signed), the only way for 3 to overflow is if
-- the offset is larger than a possible array size, since it would need to be
-- 2^64-k, where k is the small (<=8) number of bytes to be read.
checkBoundsPrim ::
  Text -> Int -> Word64 -> Word64 -> IO (Either Failure b) -> IO (Either Failure b)
checkBoundsPrim name isz off esz act
  | w > bsz || off > bsz = pure $ Left err
  | otherwise = act
  where
    msg = name <> ": array index out of bounds"
    err = F.Failure Ty.arrayFailureRef msg (natValue off)

    bsz = fromIntegral isz
    w = off + esz

type RW = PA.PrimState IO

checkedRead ::
  Text -> (PA.MutableArray RW Val, Word64) -> IO (Either Failure Val)
checkedRead name (arr, w) =
  checkBounds
    name
    (PA.sizeofMutableArray arr)
    w
    (Right <$> PA.readArray arr (fromIntegral w))

checkedWrite ::
  Text -> (PA.MutableArray RW Val, Word64, Val) -> IO (Either Failure ())
checkedWrite name (arr, w, v) =
  checkBounds
    name
    (PA.sizeofMutableArray arr)
    w
    (Right <$> PA.writeArray arr (fromIntegral w) v)

checkedIndex ::
  Text -> (PA.Array Val, Word64) -> IO (Either Failure Val)
checkedIndex name (arr, w) =
  checkBounds
    name
    (PA.sizeofArray arr)
    w
    (Right <$> PA.indexArrayM arr (fromIntegral w))

checkedRead8 :: Text -> (PA.MutableByteArray RW, Word64) -> IO (Either Failure Word64)
checkedRead8 name (arr, i) = do
  sizeof <- PA.getSizeofMutableByteArray arr
  checkBoundsPrim name sizeof i 1 $
    Right . fromIntegral <$> PA.readByteArray @Word8 arr j
  where
    j = fromIntegral i

uncheckedRead16 ::
  ByteOrder -> -- desired byte order
  PA.MutableByteArray RW ->
  Int -> -- byte offset
  IO Word16
uncheckedRead16 byteOrder arr off = do
  let fixEndianness :: Word16 -> Word16
      fixEndianness w =
        if targetByteOrder == byteOrder then w else byteSwap16 w
  w <- PA.primitive $ \s0 ->
    case arr of
      PA.MutableByteArray mba# ->
        case off of
          I# off# ->
            case readWord8ArrayAsWord16# mba# off# s0 of
              (# s1, w16# #) -> (# s1, W16# w16# #)
  pure (fixEndianness w)

checkedRead16 ::
  ByteOrder -> -- desired byte order
  Text ->
  (PA.MutableByteArray RW, Word64) -> -- (array, byte offset)
  IO (Either Failure Word64)
checkedRead16 byteOrder name (arr, iW) = do
  sizeof <- PA.getSizeofMutableByteArray arr
  checkBoundsPrim name sizeof iW 2 $ do
    let !off = fromIntegral iW :: Int
    w <- uncheckedRead16 byteOrder arr off
    pure $ Right (fromIntegral w)

checkedRead24 ::
  ByteOrder ->
  Text ->
  (PA.MutableByteArray RW, Word64) ->
  IO (Either Failure Word64)
checkedRead24 byteOrder name (arr, iW) = do
  sizeof <- PA.getSizeofMutableByteArray arr
  checkBoundsPrim name sizeof iW 3 $ do
    let !off = fromIntegral iW :: Int
    w16 <- uncheckedRead16 byteOrder arr off
    w8 <- PA.readByteArray @Word8 arr (off + 2)
    let result =
          if byteOrder == BigEndian
            then (fromIntegral w16 `shiftL` 8) .|. fromIntegral w8
            else (fromIntegral w8 `shiftL` 16) .|. fromIntegral w16
    pure $ Right result

uncheckedRead32 ::
  ByteOrder -> -- desired byte order
  PA.MutableByteArray RW ->
  Int -> -- byte offset
  IO Word32
uncheckedRead32 byteOrder arr off = do
  let fixEndianness :: Word32 -> Word32
      fixEndianness w =
        if targetByteOrder == byteOrder then w else byteSwap32 w
  w <- PA.primitive $ \s0 ->
    case arr of
      PA.MutableByteArray mba# ->
        case off of
          I# off# ->
            case readWord8ArrayAsWord32# mba# off# s0 of
              (# s1, w32# #) -> (# s1, W32# w32# #)
  pure (fixEndianness w)

checkedRead32 :: ByteOrder -> Text -> (PA.MutableByteArray RW, Word64) -> IO (Either Failure Word64)
checkedRead32 byteOrder name (arr, iW) = do
  sizeof <- PA.getSizeofMutableByteArray arr
  checkBoundsPrim name sizeof iW 4 $ do
    let !off = fromIntegral iW :: Int
    w <- uncheckedRead32 byteOrder arr off
    pure $ Right (fromIntegral w)

checkedRead40 :: ByteOrder -> Text -> (PA.MutableByteArray RW, Word64) -> IO (Either Failure Word64)
checkedRead40 byteOrder name (arr, iW) = do
  sizeof <- PA.getSizeofMutableByteArray arr
  checkBoundsPrim name sizeof iW 5 $ do
    let !off = fromIntegral iW :: Int
    w32 <- uncheckedRead32 byteOrder arr off
    w8 <- PA.readByteArray @Word8 arr (off + 4)
    let result =
          if byteOrder == BigEndian
            then (fromIntegral w32 `shiftL` 8) .|. fromIntegral w8
            else (fromIntegral w8 `shiftL` 32) .|. fromIntegral w32
    pure $ Right result

checkedRead64 :: ByteOrder -> Text -> (PA.MutableByteArray RW, Word64) -> IO (Either Failure Word64)
checkedRead64 byteOrder name (arr, i) = do
  sizeof <- PA.getSizeofMutableByteArray arr
  checkBoundsPrim name sizeof i 8 $ do
    let !off = fromIntegral i :: Int
        fixEndianness :: Word64 -> Word64
        fixEndianness w =
          if targetByteOrder == byteOrder then w else byteSwap64 w
    w <- PA.primitive $ \s0 ->
      case arr of
        PA.MutableByteArray mba# ->
          case off of
            I# off# ->
              case readWord8ArrayAsWord64# mba# off# s0 of
                (# s1, w64# #) -> (# s1, W64# w64# #)
    pure $ Right (fromIntegral (fixEndianness w))

checkedWrite8 :: Text -> (PA.MutableByteArray RW, Word64, Word64) -> IO (Either Failure ())
checkedWrite8 name (arr, i, v) = do
  sizeof <- PA.getSizeofMutableByteArray arr
  checkBoundsPrim name sizeof i 1 $ do
    PA.writeByteArray arr j (fromIntegral v :: Word8)
    pure (Right ())
  where
    j = fromIntegral i

checkedWrite16 :: ByteOrder -> Text -> (PA.MutableByteArray RW, Word64, Word64) -> IO (Either Failure ())
checkedWrite16 byteOrder name (arr, iW, v0) = do
  sizeof <- PA.getSizeofMutableByteArray arr
  checkBoundsPrim name sizeof iW 2 $ do
    let !off = fromIntegral iW :: Int
        !vBE =
          if targetByteOrder == byteOrder
            then fromIntegral v0 :: Word16
            else byteSwap16 (fromIntegral v0 :: Word16)
    PA.primitive_ $ \s0 ->
      case arr of
        PA.MutableByteArray mba# ->
          case off of
            I# off# ->
              case vBE of
                W16# w# ->
                  writeWord8ArrayAsWord16# mba# off# w# s0
    pure (Right ())

checkedWrite32 :: ByteOrder -> Text -> (PA.MutableByteArray RW, Word64, Word64) -> IO (Either Failure ())
checkedWrite32 byteOrder name (arr, iW, v0) = do
  sizeof <- PA.getSizeofMutableByteArray arr
  checkBoundsPrim name sizeof iW 4 $ do
    let !off = fromIntegral iW :: Int
        !vBE =
          if targetByteOrder == byteOrder
            then fromIntegral v0 :: Word32
            else byteSwap32 (fromIntegral v0 :: Word32)
    PA.primitive_ $ \s0 ->
      case arr of
        PA.MutableByteArray mba# ->
          case off of
            I# off# ->
              case vBE of
                W32# w# ->
                  writeWord8ArrayAsWord32# mba# off# w# s0
    pure (Right ())

checkedWrite64 :: ByteOrder -> Text -> (PA.MutableByteArray RW, Word64, Word64) -> IO (Either Failure ())
checkedWrite64 byteOrder name (arr, iW, v0) = do
  sizeof <- PA.getSizeofMutableByteArray arr
  checkBoundsPrim name sizeof iW 8 $ do
    let !off = fromIntegral iW :: Int
        !vBE =
          if targetByteOrder == byteOrder
            then fromIntegral v0 :: Word64
            else byteSwap64 (fromIntegral v0 :: Word64)
    PA.primitive_ $ \s0 ->
      case arr of
        PA.MutableByteArray mba# ->
          case off of
            I# off# ->
              case vBE of
                W64# w# ->
                  writeWord8ArrayAsWord64# mba# off# w# s0
    pure (Right ())

-- index single byte
checkedIndex8 :: Text -> (PA.ByteArray, Word64) -> IO (Either Failure Word64)
checkedIndex8 name (arr, i) =
  checkBoundsPrim name (PA.sizeofByteArray arr) i 1 . pure $
    let j = fromIntegral i
     in Right . fromIntegral $ PA.indexByteArray @Word8 arr j

uncheckedIndex16 ::
  ByteOrder -> -- desired byte order
  PA.ByteArray ->
  Int -> -- byte offset
  IO Word16
uncheckedIndex16 byteOrder arr off = do
  let fixEndianness :: Word16 -> Word16
      fixEndianness w =
        if targetByteOrder == byteOrder then w else byteSwap16 w
  let w = case arr of
        PA.ByteArray ba# ->
          case off of
            I# off# ->
              W16# (indexWord8ArrayAsWord16# ba# off#)
  pure (fixEndianness w)

-- index 16 big-endian
checkedIndex16 :: ByteOrder -> Text -> (PA.ByteArray, Word64) -> IO (Either Failure Word64)
checkedIndex16 byteOrder name (arr, iW) =
  checkBoundsPrim name (PA.sizeofByteArray arr) iW 2 $ do
    let !off = fromIntegral iW :: Int
    w <- uncheckedIndex16 byteOrder arr off
    pure $ Right (fromIntegral w)

-- index 24 big-endian
checkedIndex24 :: ByteOrder -> Text -> (PA.ByteArray, Word64) -> IO (Either Failure Word64)
checkedIndex24 byteOrder name (arr, i) =
  checkBoundsPrim name (PA.sizeofByteArray arr) i 3 $ do
    let !off = fromIntegral i :: Int
    w16 <- uncheckedIndex16 byteOrder arr off
    let w8 = PA.indexByteArray @Word8 arr (off + 2)
    let result =
          if byteOrder == BigEndian
            then (fromIntegral w16 `shiftL` 8) .|. fromIntegral w8
            else (fromIntegral w8 `shiftL` 16) .|. fromIntegral w16
    pure $ Right result

uncheckedIndex32 ::
  ByteOrder -> -- desired byte order
  PA.ByteArray ->
  Int -> -- byte offset
  IO Word32
uncheckedIndex32 byteOrder arr off = do
  let fixEndianness :: Word32 -> Word32
      fixEndianness w =
        if targetByteOrder == byteOrder then w else byteSwap32 w
  let w = case arr of
        PA.ByteArray ba# ->
          case off of
            I# off# ->
              W32# (indexWord8ArrayAsWord32# ba# off#)
  pure (fixEndianness w)

-- index 32 big-endian
checkedIndex32 :: ByteOrder -> Text -> (PA.ByteArray, Word64) -> IO (Either Failure Word64)
checkedIndex32 byteOrder name (arr, iW) =
  checkBoundsPrim name (PA.sizeofByteArray arr) iW 4 $ do
    let !off = fromIntegral iW :: Int
    w <- uncheckedIndex32 byteOrder arr off
    pure $ Right (fromIntegral w)

-- index 40 big-endian
checkedIndex40 :: ByteOrder -> Text -> (PA.ByteArray, Word64) -> IO (Either Failure Word64)
checkedIndex40 byteOrder name (arr, i) =
  checkBoundsPrim name (PA.sizeofByteArray arr) i 5 $ do
    let !off = fromIntegral i :: Int
    w32 <- uncheckedIndex32 byteOrder arr off
    let w8 = PA.indexByteArray @Word8 arr (off + 4)
    let result =
          if byteOrder == BigEndian
            then (fromIntegral w32 `shiftL` 8) .|. fromIntegral w8
            else (fromIntegral w8 `shiftL` 32) .|. fromIntegral w32
    pure $ Right result

-- index 64 big-endian
checkedIndex64 :: ByteOrder -> Text -> (PA.ByteArray, Word64) -> IO (Either Failure Word64)
checkedIndex64 byteOrder name (arr, i) =
  checkBoundsPrim name (PA.sizeofByteArray arr) i 8 $ do
    let !off = fromIntegral i :: Int
        fixEndianness :: Word64 -> Word64
        fixEndianness w =
          if targetByteOrder == byteOrder then w else byteSwap64 w
    let w = case arr of
          PA.ByteArray ba# ->
            case off of
              I# off# ->
                W64# (indexWord8ArrayAsWord64# ba# off#)
    pure $ Right (fromIntegral (fixEndianness w))

-- JSON replacement implementations
jsonNull, jsonTrue, jsonFalse :: Val
jsonArr, jsonObj :: USeq -> Val
no'buf, line'buf, block'buf :: Closure
read'mode, write'mode, append'mode, read'write'mode :: Closure
absolute'seek, relative'seek, seek'from'end :: Closure
std'in, std'out, std'err :: Closure
-- Built at the same time to attempt to share references. Only the entries
-- active under the current settings (JIT.Config.Replacements) are in them.
functionReplacements, functionUnreplacements :: Map Reference Reference
(functionReplacements, functionUnreplacements) =
  (Map.fromList processed, Map.fromList $ swap <$> processed)
  where
    swap (x, y) = (y, x)
    processed =
      [ process (str, pos, ff)
      | (str, pos, ff, use) <- functionReplacementList,
        JIT.replacementActive use
      ]
jsonNull = BoxedVal $ Enum TT.jsonNullTag
jsonTrue = BoxedVal . Data1 TT.jsonBoolTag $ BoolVal True
jsonFalse = BoxedVal . Data1 TT.jsonBoolTag $ BoolVal False

jsonArr sq = BoxedVal . Data1 TT.jsonArrTag $ encodeVal sq

jsonObj sq = BoxedVal . Data1 TT.jsonObjTag $ encodeVal sq

jsonNum :: TL.Text -> Val
jsonNum n = BoxedVal . Data1 TT.jsonNumTag $ encodeVal n

jsonText :: Val -> Val
jsonText v = BoxedVal $ Data1 TT.jsonTextTag v

data JsonParseError = JPErr Text Int TL.Text

renderJsonParseError :: JsonParseError -> Text
renderJsonParseError (JPErr msg pos rem) =
  "JSON parsing error at position "
    <> pack (show pos)
    <> ": "
    <> msg
    <> "\n  Remainder of line: "
    <> fromLazyText line
  where
    line = TL.takeWhile (not . (== '\n')) rem

encodeJsonParseError :: JsonParseError -> Val
encodeJsonParseError (JPErr msg pos rem) =
  BoxedVal $
    DataC
      TT.jsonParseErrorTag
      [encodeVal msg, NatVal n, encodeVal rem]
  where
    n
      | pos < 0 = 0
      | otherwise = fromIntegral pos

tlSplitAt :: Int64 -> TL.Text -> (TL.Text, TL.Text)
tlSplitAt = loop . fromIntegral
  where
    loop !_ TL.Empty = (TL.empty, TL.empty)
    loop n t | n <= 0 = (TL.empty, t)
    loop n (TL.Chunk t@(TS.Text arr off len) ts)
      | m > 0, m >= len = (TL.Chunk t TL.empty, ts)
      | m > 0 =
          ( TL.Chunk (TS.Text arr off m) TL.empty,
            TL.Chunk (TS.Text arr (off + m) (len - m)) ts
          )
      | (pre, post) <- loop (n + m) ts =
          (TL.Chunk t pre, post)
      where
        m = TS.measureOff n t

parseJson :: Text -> Either JsonParseError (Val, Text)
parseJson initial =
  fmap fromLazyText <$> root (toLazyText initial)
  where
    err :: Text -> TL.Text -> Either JsonParseError a
    err msg rest = Left $ JPErr msg pos rest
      where
        pos = Util.Text.size initial - fromIntegral (TL.length rest)

    root = main . TL.stripStart

    numberStart '-' = True
    numberStart c = isDigit c

    number txt = case sign txt of
      0 -> Nothing
      n -> Just (tlSplitAt n txt)

    sign txt = case TL.uncons txt of
      Just ('-', txt) -> firstDigit 1 txt
      _ -> firstDigit 0 txt

    firstDigit !n txt = case TL.uncons txt of
      Just ('0', txt) -> decimal (n + 1) txt
      Just (c, txt)
        | '1' <= c, c <= '9' -> whole (n + 1) txt
      _ -> 0

    whole !n (TL.span isDigit -> (pre, txt)) =
      decimal (n + TL.length pre) txt

    decimal !n txt = case TL.uncons txt of
      Just ('.', txt)
        | (pre, txt) <- TL.span isDigit txt,
          not (TL.null pre) ->
            exponent (n + 1 + TL.length pre) txt
      _ -> exponent n txt

    exponent !n txt = case TL.uncons txt of
      Just (c, txt) | c == 'e' || c == 'E' -> case TL.uncons txt of
        Just (c, txt) | c == '-' || c == '+' -> digits (n + 2) txt
        _ -> digits (n + 1) txt
      _ -> n

    digits !n (TL.takeWhile isDigit -> pre) = n + TL.length pre

    main txt0 = case TL.uncons txt0 of
      Nothing -> err "unexpected end of file" txt0
      Just ('{', txt) -> obj Sq.empty txt
      Just ('[', txt) -> array Sq.empty txt
      Just ('"', _) -> first jsonText <$> textLit txt0
      Just ('n', txt)
        | (pre, post) <- tlSplitAt 3 txt ->
            if pre == "ull"
              then pure (jsonNull, post)
              else err "expected null" txt0
      Just ('t', txt)
        | (pre, post) <- tlSplitAt 3 txt ->
            if pre == "rue"
              then pure (jsonTrue, post)
              else err "expected true" txt0
      Just ('f', txt)
        | (pre, post) <- tlSplitAt 4 txt ->
            if pre == "alse"
              then pure (jsonFalse, post)
              else err "expected false" txt0
      Just (c, _)
        | numberStart c,
          Just (n, rest) <- number txt0 ->
            pure (jsonNum n, rest)
      _ -> err ("unknown token: " <> tok) txt0
        where
          tok = fromLazyText (TL.take 10 txt0)

    array :: Sq.Seq Val -> TL.Text -> Either JsonParseError (Val, TL.Text)
    array acc (TL.stripStart -> txt) = case TL.uncons txt of
      Nothing ->
        err "unexpected end of file while parsing an array" txt
      Just (']', rest) ->
        pure (jsonArr acc, rest)
      _ ->
        main txt >>= \case
          (el, TL.stripStart -> rest) -> case TL.uncons rest of
            Just (',', rest) -> array (acc Sq.|> el) rest
            Just (']', rest) -> pure (jsonArr $ acc Sq.|> el, rest)
            _ ->
              err "expected ',' or ']'" rest

    obj :: Sq.Seq Val -> TL.Text -> Either JsonParseError (Val, TL.Text)
    obj acc (TL.stripStart -> txt) = case TL.uncons txt of
      Nothing ->
        err "unexpected end of file while parsing an object" txt
      Just ('}', rest) ->
        pure (jsonObj acc, rest)
      _ ->
        entry txt >>= \case
          (el, TL.stripStart -> rest) -> case TL.uncons rest of
            Just (',', rest) -> obj (acc Sq.|> el) rest
            Just ('}', rest) -> pure (jsonObj $ acc Sq.|> el, rest)
            _ -> err "expected ',' or '}'" rest

    entry txt =
      textLit txt >>= \case
        (key, TL.stripStart -> txt) -> case TL.uncons txt of
          Just (':', txt) ->
            first (Tup2V key) <$> root txt
          _ -> err "expected ':'" txt

    textLit :: TL.Text -> Either JsonParseError (Val, TL.Text)
    textLit txt = case TL.uncons txt of
      Just ('"', rest) -> textBody txt [] rest
      _ -> err "expected text literal" txt

    hexDig txt =
      TL.uncons txt >>= \case
        (c, rest)
          | '0' <= c, c <= '9' -> Just (digitToInt c, rest)
          | 'a' <= c, c <= 'f' -> Just (10 + (ord c - ord 'a'), rest)
          | 'A' <= c, c <= 'F' -> Just (10 + (ord c - ord 'A'), rest)
          | otherwise -> Nothing

    uescape txt = do
      (a, txt) <- hexDig txt
      (b, txt) <- hexDig txt
      (c, txt) <- hexDig txt
      (d, txt) <- hexDig txt
      pure (((((a * 16) + b) * 16) + c) * 16 + d, txt)

    special c = c == '"' || c == '\\'

    textBody :: TL.Text -> [TL.Text] -> TL.Text -> Either JsonParseError (Val, TL.Text)
    textBody txt0 acc txt
      | (pre, txt) <- TL.break special txt,
        acc <- pre : acc =
          case TL.uncons txt of
            Just ('"', txt) ->
              pure (encodeVal @TL.Text . TL.concat $ reverse acc, txt)
            Just ('\\', txt) -> case TL.uncons txt of
              Just ('f', txt) -> textBody txt0 ("\f" : acc) txt
              Just ('n', txt) -> textBody txt0 ("\n" : acc) txt
              Just ('r', txt) -> textBody txt0 ("\r" : acc) txt
              Just ('t', txt) -> textBody txt0 ("\t" : acc) txt
              Just ('b', txt) -> textBody txt0 ("\b" : acc) txt
              Just ('/', txt) -> textBody txt0 ("/" : acc) txt
              Just ('\\', txt) -> textBody txt0 ("\\" : acc) txt
              Just ('"', txt) -> textBody txt0 ("\"" : acc) txt
              Just ('u', txt)
                | Just (n, txt) <- uescape txt ->
                    textBody txt0 (TL.singleton (chr n) : acc) txt
              _ -> err "expected text literal" txt0
            _ -> err "expected text literal" txt0

emitJson :: Closure -> IO Text
emitJson =
  evaluate . Util.Text.fromTextUnchunked . TB.toText . emitJson0

emitJson0 :: Closure -> TB.StrictTextBuilder
emitJson0 = \case
  Enum t
    | TT.jsonNullTag == t -> TB.fromText "null"
  Data1 t v
    | TT.jsonBoolTag == t,
      BoolVal b <- v ->
        TB.fromText $ if b then "true" else "false"
    | TT.jsonNumTag == t,
      BoxedVal (TextC tx) <- v ->
        Util.Text.foldMapChunks TB.fromText tx
    | TT.jsonObjTag == t,
      BoxedVal (ListC sq) <- v ->
        renderObject $ fmap emitPair sq
    | TT.jsonTextTag == t,
      BoxedVal (TextC tx) <- v ->
        literalForm tx
    | TT.jsonArrTag == t,
      BoxedVal (ListC sq) <- v ->
        renderArray $ fmap emitJsonVal sq
  c -> exn [] $ "Json.toText: unrecognized Json value: " ++ show c
  where
    emitJsonVal (BoxedVal c) = emitJson0 c
    emitJsonVal v =
      exn [] $ "Json.toText: unrecognized Json value: " ++ show v

    commaSep = fold . Sq.intersperse (TB.fromChar ',')
    renderArray s = TB.fromChar '[' <> commaSep s <> TB.fromChar ']'
    renderObject s = TB.fromChar '{' <> commaSep s <> TB.fromChar '}'

    emitPair (Tup2V x y)
      | BoxedVal (TextC tx) <- x =
          mapping tx (emitJsonVal y)
    emitPair v =
      exn [] $ "Json.toText: unrecognized Json object pair: " ++ show v

    mapping key val = literalForm key <> TB.fromChar ':' <> val

    special c = ord c <= 31 || c == '"' || c == '\\'

    literalForm tx =
      TB.fromChar '"'
        <> Util.Text.foldMapChunks escape tx
        <> TB.fromChar '"'

    escape tx
      | (pre, rest) <- TS.break special tx =
          TB.fromText pre <> escape1 rest

    hexCode c =
      TB.fromText . TS.pack $ replicate (2 - length s) '0' ++ s
      where
        s = showHex (ord c) ""

    escape1 tx = case TS.uncons tx of
      Nothing -> mempty
      Just (c, rest) -> chs <> escape rest
        where
          chs
            | '"' <- c = TB.fromText "\\\""
            | '\\' <- c = TB.fromText "\\\\"
            | '\b' <- c = TB.fromText "\\b"
            | '\f' <- c = TB.fromText "\\f"
            | '\n' <- c = TB.fromText "\\n"
            | '\r' <- c = TB.fromText "\\r"
            | '\t' <- c = TB.fromText "\\t"
            | ord c <= 31 = TB.fromText "\\u00" <> hexCode c
            | otherwise = TB.fromChar c

-- A ForeignConvention explains how to encode foreign values as
-- unison types. Depending on the situation, this can take three
-- forms.
--
--   1. Reading/writing directly from/to the stack
--   2. Reading a tuple directly from the stack
--   3. Translating a standalone value
--
-- The first is used when the value in question is the one that is
-- going to be directly on the stack, to allow for slight
-- optimization (e.g. an `Either` only requires reading/writing the
-- boxed portion of the stack). For compound types, though, it's
-- necessary to be able to de/encode a value that was nested inside
-- something else.
--
-- The second is used for multi-argument foreign functions. The
-- default implementation expects a single argument, and reads at
-- that specific index. But, tuples and the unit type can override
-- to read multiple arguments directly from the stack. This works
-- out better than having a separate class with a default
-- ForeignConvention instance, because the latter requires
-- incoherence to work as expected.
--
-- We can give a default implementation of the stack operations in
-- terms of the other coding.
class ForeignConvention a where
  readAtIndex :: Stack -> Int -> IO a
  readsAt :: Stack -> Args -> IO a
  decodeVal :: Val -> IO a

  readAtIndex stk i = peekOff stk i >>= decodeVal

  readsAt stk (VArg1 i) = readAtIndex stk i
  readsAt _ args = readsAtError "one argument" args

  writeBack :: Stack -> a -> IO ()
  encodeVal :: a -> Val

  writeBack stk v = poke stk (encodeVal v)

readsAtError :: String -> Args -> IO a
readsAtError expect args = throwIO $ Panic msg Nothing
  where
    msg = "readsAt: expected " ++ expect ++ ", got: " ++ show args

foreignConventionError :: String -> Val -> IO a
foreignConventionError ty v = throwIO $ Panic msg (Just v)
  where
    msg = "mismatched foreign calling convention for `" ++ ty ++ "`"

instance
  ( ForeignConvention a,
    ForeignConvention b
  ) =>
  ForeignConvention (Either a b)
  where
  decodeVal (BoxedVal (Data1 t v))
    | t == TT.leftTag = Left <$> decodeVal v
    | otherwise = Right <$> decodeVal v
  decodeVal v = foreignConventionError "Either" v

  encodeVal (Left x) =
    BoxedVal . Data1 TT.leftTag $ encodeVal x
  encodeVal (Right y) =
    BoxedVal . Data1 TT.rightTag $ encodeVal y

  readAtIndex stk i =
    bpeekOff stk i >>= \case
      Data1 t v
        | t == TT.leftTag -> Left <$> decodeVal v
        | otherwise -> Right <$> decodeVal v
      c -> foreignConventionError "Either" (BoxedVal c)

  writeBack stk (Left x) =
    bpoke stk . Data1 TT.leftTag $ encodeVal x
  writeBack stk (Right y) =
    bpoke stk . Data1 TT.rightTag $ encodeVal y

instance (ForeignConvention a) => ForeignConvention (Maybe a) where
  decodeVal (BoxedVal (Enum _)) = pure Nothing
  decodeVal (BoxedVal (Data1 _ v)) = Just <$> decodeVal v
  decodeVal v = foreignConventionError "Maybe" v

  encodeVal Nothing = noneVal
  encodeVal (Just v) = someVal (encodeVal v)

  readAtIndex stk i =
    bpeekOff stk i >>= \case
      Data1 _ v -> Just <$> decodeVal v
      Enum _ -> pure Nothing
      c -> foreignConventionError "Maybe" (BoxedVal c)

  writeBack stk Nothing = bpoke stk noneClo
  writeBack stk (Just v) = bpoke stk (someClo (encodeVal v))

noneClo :: Closure
noneClo = Enum TT.noneTag

noneVal :: Val
noneVal = BoxedVal noneClo

someClo :: Val -> Closure
someClo v = Data1 TT.someTag v

someVal :: Val -> Val
someVal v = BoxedVal (someClo v)

instance ForeignConvention Int where
  decodeVal (IntVal v) = pure v
  decodeVal (NatVal v) = pure $ fromIntegral v
  decodeVal v = foreignConventionError "Int" v
  encodeVal = IntVal

  readAtIndex stk i = upeekOff stk i
  writeBack stk v = upokeT stk v intTypeTag

-- We don't have a clear mapping from these types to Unison types, most are just mapped to Nats.

instance ForeignConvention Word8 where
  decodeVal (NatVal v) = pure $ fromIntegral v
  decodeVal v = foreignConventionError "Word8" v
  encodeVal w = NatVal $ fromIntegral w

  readAtIndex stk i = fromIntegral <$> peekOffN stk i
  writeBack stk v = pokeN stk $ fromIntegral v

instance ForeignConvention Word16 where
  decodeVal (NatVal v) = pure $ fromIntegral v
  decodeVal v = foreignConventionError "Word16" v
  encodeVal w = NatVal $ fromIntegral w

  readAtIndex stk i = fromIntegral <$> peekOffN stk i
  writeBack stk v = pokeN stk $ fromIntegral v

instance ForeignConvention Word32 where
  decodeVal (NatVal v) = pure $ fromIntegral v
  decodeVal v = foreignConventionError "Word32" v
  encodeVal w = NatVal $ fromIntegral w

  readAtIndex stk i = fromIntegral <$> upeekOff stk i
  writeBack stk v = pokeN stk $ fromIntegral v

instance ForeignConvention Word64 where
  decodeVal (NatVal w) = pure w
  decodeVal v = foreignConventionError "Word64" v
  encodeVal w = NatVal w

  readAtIndex stk i = peekOffN stk i
  writeBack stk w = pokeN stk w

instance ForeignConvention Int8 where
  decodeVal (IntVal v) = pure $ fromIntegral v
  decodeVal v = foreignConventionError "Int8" v
  encodeVal w = IntVal $ fromIntegral w

  readAtIndex stk i = fromIntegral <$> peekOffN stk i
  writeBack stk v = pokeI stk $ fromIntegral v

instance ForeignConvention Int16 where
  decodeVal (IntVal v) = pure $ fromIntegral v
  decodeVal v = foreignConventionError "Int16" v
  encodeVal w = IntVal $ fromIntegral w

  readAtIndex stk i = fromIntegral <$> peekOffN stk i
  writeBack stk v = pokeI stk $ fromIntegral v

instance ForeignConvention Int32 where
  decodeVal (IntVal v) = pure $ fromIntegral v
  decodeVal v = foreignConventionError "Int32" v
  encodeVal w = IntVal $ fromIntegral w

  readAtIndex stk i = fromIntegral <$> upeekOff stk i
  writeBack stk v = pokeI stk $ fromIntegral v

instance ForeignConvention Int64 where
  decodeVal (IntVal v) = pure $ fromIntegral v
  decodeVal v = foreignConventionError "Int64" v
  encodeVal w = IntVal $ fromIntegral w

  readAtIndex stk i = fromIntegral <$> upeekOff stk i
  writeBack stk v = pokeI stk $ fromIntegral v

instance ForeignConvention Char where
  decodeVal (CharVal c) = pure c
  decodeVal v = foreignConventionError "Char" v

  encodeVal c = CharVal c

  readAtIndex = peekOffC
  writeBack = pokeC

instance ForeignConvention Float where
  decodeVal (DoubleVal d) = pure $ double2Float d
  decodeVal v = foreignConventionError "Float" v

  encodeVal f = DoubleVal (float2Double f)

  readAtIndex stk i = double2Float <$> peekOffD stk i
  writeBack stk f = pokeD stk $ float2Double f

unitClo :: Closure
unitClo = Enum TT.unitTag

unitVal :: Val
unitVal = BoxedVal unitClo

instance ForeignConvention () where
  decodeVal _ = pure ()
  encodeVal _ = unitVal

  readsAt _ ZArgs = pure ()
  readsAt _ as = readsAtError "zero arguments" as

  readAtIndex _ _ = pure ()
  writeBack stk _ = bpoke stk $ unitClo

pattern ConsC :: Val -> Val -> Closure
pattern ConsC x y <- Data2 _ x y
  where
    ConsC x y = Data2 TT.pairTag x y

pattern ConsV x y = BoxedVal (ConsC x y)

pattern Tup2C :: Val -> Val -> Closure
pattern Tup2C x y <- ConsC x (ConsV y _)
  where
    Tup2C x y = ConsC x (ConsV y unitVal)

pattern Tup2V x y = BoxedVal (Tup2C x y)

decodeTup2 :: (ForeignConvention a, ForeignConvention b) => Closure -> IO (a, b)
decodeTup2 (Tup2C x y) = (,) <$> decodeVal x <*> decodeVal y
decodeTup2 c = foreignConventionError "Pair" (BoxedVal c)

encodeTup2 :: (ForeignConvention a, ForeignConvention b) => (a, b) -> Closure
encodeTup2 (x, y) = Tup2C (encodeVal x) (encodeVal y)

instance
  ( ForeignConvention a,
    ForeignConvention b
  ) =>
  ForeignConvention (a, b)
  where
  decodeVal (BoxedVal v) = decodeTup2 v
  decodeVal v = foreignConventionError "Pair" v
  encodeVal p = BoxedVal $ encodeTup2 p

  readsAt stk (VArg2 i j) =
    (,)
      <$> readAtIndex stk i
      <*> readAtIndex stk j
  readsAt _ as = readsAtError "two arguments" as

  readAtIndex stk i = bpeekOff stk i >>= decodeTup2
  writeBack stk p = bpoke stk $ encodeTup2 p

pattern Tup3C x y z = ConsC x (Tup2V y z)

pattern Tup3V x y z = BoxedVal (Tup3C x y z)

decodeTup3 :: (ForeignConvention a, ForeignConvention b, ForeignConvention c) => Closure -> IO (a, b, c)
decodeTup3 (Tup3C x y z) =
  (,,) <$> decodeVal x <*> decodeVal y <*> decodeVal z
decodeTup3 c = foreignConventionError "Triple" (BoxedVal c)

encodeTup3 :: (ForeignConvention a, ForeignConvention b, ForeignConvention c) => (a, b, c) -> Closure
encodeTup3 (x, y, z) = Tup3C (encodeVal x) (encodeVal y) (encodeVal z)

instance
  ( ForeignConvention a,
    ForeignConvention b,
    ForeignConvention c
  ) =>
  ForeignConvention (a, b, c)
  where
  decodeVal (BoxedVal v) = decodeTup3 v
  decodeVal v = foreignConventionError "Triple" v
  encodeVal p = BoxedVal $ encodeTup3 p

  readsAt stk (VArgN v) =
    (,,)
      <$> readAtIndex stk (PA.indexPrimArray v 0)
      <*> readAtIndex stk (PA.indexPrimArray v 1)
      <*> readAtIndex stk (PA.indexPrimArray v 2)
  readsAt _ as = readsAtError "three arguments" as

  readAtIndex stk i = bpeekOff stk i >>= decodeTup3
  writeBack stk p = bpoke stk $ encodeTup3 p

pattern Tup4C w x y z = ConsC w (Tup3V x y z)

pattern Tup4V w x y z = BoxedVal (Tup4C w x y z)

decodeTup4 :: (ForeignConvention a, ForeignConvention b, ForeignConvention c, ForeignConvention d) => Closure -> IO (a, b, c, d)
decodeTup4 (Tup4C w x y z) =
  (,,,) <$> decodeVal w <*> decodeVal x <*> decodeVal y <*> decodeVal z
decodeTup4 c = foreignConventionError "Quadruple" (BoxedVal c)

encodeTup4 :: (ForeignConvention a, ForeignConvention b, ForeignConvention c, ForeignConvention d) => (a, b, c, d) -> Closure
encodeTup4 (w, x, y, z) =
  Tup4C (encodeVal w) (encodeVal x) (encodeVal y) (encodeVal z)

instance
  ( ForeignConvention a,
    ForeignConvention b,
    ForeignConvention c,
    ForeignConvention d
  ) =>
  ForeignConvention (a, b, c, d)
  where
  decodeVal (BoxedVal v) = decodeTup4 v
  decodeVal v = foreignConventionError "Quadruple" v

  encodeVal p = BoxedVal $ encodeTup4 p

  readsAt stk (VArgN v) =
    (,,,)
      <$> readAtIndex stk (PA.indexPrimArray v 0)
      <*> readAtIndex stk (PA.indexPrimArray v 1)
      <*> readAtIndex stk (PA.indexPrimArray v 2)
      <*> readAtIndex stk (PA.indexPrimArray v 3)
  readsAt _ as = readsAtError "four arguments" as

  readAtIndex stk i = bpeekOff stk i >>= decodeTup4
  writeBack stk p = bpoke stk $ encodeTup4 p

pattern Tup5C v w x y z = ConsC v (Tup4V w x y z)

decodeTup5 :: (ForeignConvention a, ForeignConvention b, ForeignConvention c, ForeignConvention d, ForeignConvention e) => Closure -> IO (a, b, c, d, e)
decodeTup5 (Tup5C v w x y z) =
  (,,,,) <$> decodeVal v <*> decodeVal w <*> decodeVal x <*> decodeVal y <*> decodeVal z
decodeTup5 c = foreignConventionError "Quintuple" (BoxedVal c)

encodeTup5 :: (ForeignConvention a, ForeignConvention b, ForeignConvention c, ForeignConvention d, ForeignConvention e) => (a, b, c, d, e) -> Closure
encodeTup5 (v, w, x, y, z) =
  Tup5C (encodeVal v) (encodeVal w) (encodeVal x) (encodeVal y) (encodeVal z)

instance
  ( ForeignConvention a,
    ForeignConvention b,
    ForeignConvention c,
    ForeignConvention d,
    ForeignConvention e
  ) =>
  ForeignConvention (a, b, c, d, e)
  where
  decodeVal (BoxedVal c) = decodeTup5 c
  decodeVal v = foreignConventionError "Quintuple" v

  encodeVal = BoxedVal . encodeTup5

  readsAt stk (VArgN v) =
    (,,,,)
      <$> readAtIndex stk (PA.indexPrimArray v 0)
      <*> readAtIndex stk (PA.indexPrimArray v 1)
      <*> readAtIndex stk (PA.indexPrimArray v 2)
      <*> readAtIndex stk (PA.indexPrimArray v 3)
      <*> readAtIndex stk (PA.indexPrimArray v 4)
  readsAt _ as = readsAtError "five arguments" as

  readAtIndex stk i = bpeekOff stk i >>= decodeTup5
  writeBack stk p = bpoke stk $ encodeTup5 p

pattern Tup5V v w x y z = BoxedVal (Tup5C v w x y z)

pattern Tup6C u v w x y z = ConsC u (Tup5V v w x y z)

decodeTup6 :: (ForeignConvention a, ForeignConvention b, ForeignConvention c, ForeignConvention d, ForeignConvention e, ForeignConvention f) => Closure -> IO (a, b, c, d, e, f)
decodeTup6 (Tup6C u v w x y z) =
  (,,,,,) <$> decodeVal u <*> decodeVal v <*> decodeVal w <*> decodeVal x <*> decodeVal y <*> decodeVal z
decodeTup6 c = foreignConventionError "Sextuple" (BoxedVal c)

encodeTup6 :: (ForeignConvention a, ForeignConvention b, ForeignConvention c, ForeignConvention d, ForeignConvention e, ForeignConvention f) => (a, b, c, d, e, f) -> Closure
encodeTup6 (u, v, w, x, y, z) =
  Tup6C (encodeVal u) (encodeVal v) (encodeVal w) (encodeVal x) (encodeVal y) (encodeVal z)

instance
  ( ForeignConvention a,
    ForeignConvention b,
    ForeignConvention c,
    ForeignConvention d,
    ForeignConvention e,
    ForeignConvention f
  ) =>
  ForeignConvention (a, b, c, d, e, f)
  where
  decodeVal (BoxedVal c) = decodeTup6 c
  decodeVal v = foreignConventionError "Sextuple" v

  encodeVal = BoxedVal . encodeTup6

  readsAt stk (VArgN v) =
    (,,,,,)
      <$> readAtIndex stk (PA.indexPrimArray v 0)
      <*> readAtIndex stk (PA.indexPrimArray v 1)
      <*> readAtIndex stk (PA.indexPrimArray v 2)
      <*> readAtIndex stk (PA.indexPrimArray v 3)
      <*> readAtIndex stk (PA.indexPrimArray v 4)
      <*> readAtIndex stk (PA.indexPrimArray v 5)
  readsAt _ as = readsAtError "six arguments" as

  readAtIndex stk i = bpeekOff stk i >>= decodeTup6
  writeBack stk p = bpoke stk $ encodeTup6 p

decodeFailure :: (ForeignConvention a) => Closure -> IO (F.Failure a)
decodeFailure (DataG _ (_, args)) =
  F.Failure
    <$> decodeTypeLink (PA.indexArray args 0)
    <*> decodeText (PA.indexArray args 1)
    <*> decodeAny (PA.indexArray args 2)
decodeFailure c = foreignConventionError "Failure" (BoxedVal c)

encodeFailure :: (ForeignConvention a) => F.Failure a -> Closure
encodeFailure (F.Failure r msg v) = DataG TT.failureTag payload
  where
    payload = boxedSeg [encodeTypeLink r, encodeText msg, encodeAny v]

boxedSeg :: [Closure] -> Seg
boxedSeg cs = (useg (0 <$ cs), bseg cs)

decodeTypeLink :: Closure -> IO Reference
decodeTypeLink = marshalUnwrapForeignIO

encodeTypeLink :: Reference -> Closure
encodeTypeLink rf = Foreign (WrapReference rf)

encodeAny :: (ForeignConvention a) => a -> Closure
encodeAny v = Data1 TT.anyTag (encodeVal v)

decodeAny :: (ForeignConvention a) => Closure -> IO a
decodeAny (Data1 _ v) = decodeVal v
decodeAny c = foreignConventionError "Any" (BoxedVal c)

decodeText :: Closure -> IO Text
decodeText = marshalUnwrapForeignIO

encodeText :: Text -> Closure
encodeText tx = TextC tx

instance (ForeignConvention a) => ForeignConvention (F.Failure a) where
  decodeVal (BoxedVal v) = decodeFailure v
  decodeVal v = foreignConventionError "Failure" v
  encodeVal v = BoxedVal $ encodeFailure v

  readAtIndex stk i = bpeekOff stk i >>= decodeFailure
  writeBack stk f = bpoke stk $ encodeFailure f

decodeForeignClo :: forall a. (BuiltinForeign a) => Closure -> IO a
decodeForeignClo c
  | Just x <- maybeUnwrapBuiltin c = pure x
  | otherwise = foreignConventionError ty (BoxedVal c)
  where
    Tagged ty = builtinName :: Tagged a String

encodeForeignClo :: (BuiltinForeign a) => a -> Closure
encodeForeignClo = wrapBuiltin

decodeBuiltin :: forall a. (BuiltinForeign a) => Val -> IO a
decodeBuiltin v
  | BoxedVal c <- v = decodeForeignClo c
  | otherwise = foreignConventionError ty v
  where
    Tagged ty = builtinName :: Tagged a String

encodeBuiltin :: forall a. (BuiltinForeign a) => a -> Val
encodeBuiltin = BoxedVal . encodeForeignClo

readBuiltinAt :: forall a. (BuiltinForeign a) => Stack -> Int -> IO a
readBuiltinAt stk i = bpeekOff stk i >>= decodeForeignClo

writeBuiltin :: forall a. (BuiltinForeign a) => Stack -> a -> IO ()
writeBuiltin stk = bpoke stk . wrapBuiltin

decodeAsBuiltin :: (BuiltinForeign t) => (t -> a) -> Val -> IO a
decodeAsBuiltin k = fmap k . decodeBuiltin

encodeAsBuiltin :: (BuiltinForeign t) => (a -> t) -> a -> Val
encodeAsBuiltin k = encodeBuiltin . k

readAsBuiltin ::
  (BuiltinForeign t) => (t -> a) -> Stack -> Int -> IO a
readAsBuiltin k stk i = k <$> readBuiltinAt stk i

writeAsBuiltin :: (BuiltinForeign t) => (a -> t) -> Stack -> a -> IO ()
writeAsBuiltin k stk = writeBuiltin stk . k

instance ForeignConvention POSIXTime where
  decodeVal (IntVal i) = pure (fromIntegral i)
  decodeVal v = foreignConventionError "POSIXTime" v
  encodeVal pt = IntVal (round pt)
  readAtIndex stk i = fromIntegral <$> peekOffI stk i
  writeBack stk pt = pokeI stk (round pt)

decodeBufferMode :: Closure -> IO BufferMode
decodeBufferMode (Enum t)
  | t == TT.noBufTag = pure NoBuffering
  | t == TT.lineBufTag = pure LineBuffering
  | t == TT.blockBufTag = pure $ BlockBuffering Nothing
decodeBufferMode (Data1 t (NatVal i))
  | t == TT.sizedBlockBufTag = pure . BlockBuffering $ Just (fromIntegral i)
decodeBufferMode c = foreignConventionError "BufferMode" (BoxedVal c)

encodeBufferMode :: BufferMode -> Closure
encodeBufferMode NoBuffering = no'buf
encodeBufferMode LineBuffering = line'buf
encodeBufferMode (BlockBuffering Nothing) = block'buf
encodeBufferMode (BlockBuffering (Just n)) =
  Data1 TT.sizedBlockBufTag . NatVal $ fromIntegral n

no'buf = Enum TT.noBufTag

line'buf = Enum TT.lineBufTag

block'buf = Enum TT.blockBufTag

instance ForeignConvention BufferMode where
  decodeVal (BoxedVal c) = decodeBufferMode c
  decodeVal v = foreignConventionError "BufferMode" v

  encodeVal = BoxedVal . encodeBufferMode

  readAtIndex stk i = bpeekOff stk i >>= decodeBufferMode
  writeBack stk bm = bpoke stk (encodeBufferMode bm)

decodeIOMode :: Closure -> IO IOMode
decodeIOMode (Enum t)
  | t == TT.readModeTag = pure ReadMode
  | t == TT.writeModeTag = pure WriteMode
  | t == TT.appendModeTag = pure AppendMode
  | t == TT.readWriteModeTag = pure ReadWriteMode
decodeIOMode c = foreignConventionError "IOMode" (BoxedVal c)

encodeIOMode :: IOMode -> Closure
encodeIOMode ReadMode = read'mode
encodeIOMode WriteMode = write'mode
encodeIOMode AppendMode = append'mode
encodeIOMode ReadWriteMode = read'write'mode

read'mode = Enum TT.readModeTag

write'mode = Enum TT.writeModeTag

append'mode = Enum TT.appendModeTag

read'write'mode = Enum TT.readWriteModeTag

instance ForeignConvention IOMode where
  decodeVal (BoxedVal c) = decodeIOMode c
  decodeVal v = foreignConventionError "IOMode" v

  encodeVal = BoxedVal . encodeIOMode

  readAtIndex stk i = bpeekOff stk i >>= decodeIOMode
  writeBack stk im = bpoke stk (encodeIOMode im)

decodeSeekMode :: Closure -> IO SeekMode
decodeSeekMode (Enum t)
  | t == TT.seekAbsoluteTag = pure AbsoluteSeek
  | t == TT.seekRelativeTag = pure RelativeSeek
  | t == TT.seekEndTag = pure SeekFromEnd
decodeSeekMode v = foreignConventionError "SeekMode" (BoxedVal v)

encodeSeekMode :: SeekMode -> Closure
encodeSeekMode AbsoluteSeek = absolute'seek
encodeSeekMode RelativeSeek = relative'seek
encodeSeekMode SeekFromEnd = seek'from'end

absolute'seek = Enum TT.seekAbsoluteTag

relative'seek = Enum TT.seekRelativeTag

seek'from'end = Enum TT.seekEndTag

instance ForeignConvention SeekMode where
  decodeVal (BoxedVal c) = decodeSeekMode c
  decodeVal v = foreignConventionError "SeekMode" v

  encodeVal = BoxedVal . encodeSeekMode

  readAtIndex stk i = bpeekOff stk i >>= decodeSeekMode
  writeBack stk sm = bpoke stk (encodeSeekMode sm)

data StdHnd = StdIn | StdOut | StdErr

decodeStdHnd :: Closure -> IO StdHnd
decodeStdHnd (Enum t)
  | t == TT.stdInTag = pure StdIn
  | t == TT.stdOutTag = pure StdOut
  | t == TT.stdErrTag = pure StdErr
decodeStdHnd c = foreignConventionError "StdHandle" (BoxedVal c)

encodeStdHnd :: StdHnd -> Closure
encodeStdHnd StdIn = std'in
encodeStdHnd StdOut = std'out
encodeStdHnd StdErr = std'err

std'in = Enum TT.stdInTag

std'out = Enum TT.stdOutTag

std'err = Enum TT.stdErrTag

instance ForeignConvention StdHnd where
  decodeVal (BoxedVal c) = decodeStdHnd c
  decodeVal v = foreignConventionError "StdHandle" v

  encodeVal = BoxedVal . encodeStdHnd

  readAtIndex stk i = bpeekOff stk i >>= decodeStdHnd
  writeBack stk = bpoke stk . encodeStdHnd

-- In reality this fixes the type to be 'RClosure', but allows us to defer
-- the typechecker a bit and avoid a bunch of annoying type annotations.
-- instance {-# OVERLAPPING #-} ForeignConvention [Val] where
--   decodeVal = decode
--   readForeign (i : args) stk =
--     (args,) . toList <$> peekOffS stk i
--   readForeign _ _ = foreignCCError "[Val]"
--   writeForeign stk l = do
--     stk <- bump stk
--     stk <$ pokeS stk (Sq.fromList l)

-- In reality this fixes the type to be 'RClosure', but allows us to defer
-- the typechecker a bit and avoid a bunch of annoying type annotations.
-- instance {-# OVERLAPPING #-} ForeignConvention [Closure] where
--   readForeign (i : args) stk =
--     (args,) . fmap getBoxedVal . toList <$> peekOffS stk i
--   readForeign _ _ = foreignCCError "[Closure]"
--   writeForeign stk l = do
--     stk <- bump stk
--     stk <$ pokeS stk (Sq.fromList . fmap BoxedVal $ l)
--
-- instance ForeignConvention [Foreign] where
--   readForeign = readForeignAs (fmap marshalToForeign)
--   writeForeign = writeForeignAs (fmap Foreign)
--

instance {-# OVERLAPPING #-} ForeignConvention String where
  decodeVal = decodeAsBuiltin unpack
  encodeVal = encodeAsBuiltin pack

  readAtIndex = readAsBuiltin unpack
  writeBack = writeAsBuiltin pack

instance ForeignConvention Bool where
  decodeVal (BoolVal b) = pure b
  decodeVal v = foreignConventionError "Bool" v

  encodeVal = BoolVal

  readAtIndex = peekOffBool
  writeBack = pokeBool

instance ForeignConvention TL.Text where
  decodeVal = decodeAsBuiltin toLazyText
  encodeVal = encodeAsBuiltin fromLazyText

  readAtIndex = readAsBuiltin toLazyText
  writeBack = writeAsBuiltin fromLazyText

instance ForeignConvention Double where
  decodeVal (DoubleVal d) = pure d
  decodeVal v = foreignConventionError "Double" v

  encodeVal = DoubleVal

  readAtIndex = peekOffD
  writeBack = pokeD

instance ForeignConvention Val where
  decodeVal = pure
  encodeVal = id

  readAtIndex = peekOff
  writeBack = poke

instance ForeignConvention Closure where
  decodeVal (BoxedVal c) = pure c
  decodeVal v = foreignConventionError "Closure" v

  encodeVal = BoxedVal

  readAtIndex = bpeekOff
  writeBack = bpoke

-- | A @PinnedByteArray@: a heap byte array or bytes outside the heap
-- (Unison.Runtime.Borrowed).
instance ForeignConvention Pinned where
  decodeVal (BoxedVal (Foreign (WrapMutableByteArray m))) = pure (PinnedHeap m)
  decodeVal (BoxedVal (Foreign (WrapBorrowed b))) = pure (PinnedOut b)
  decodeVal v = foreignConventionError "PinnedByteArray" v
  encodeVal (PinnedHeap m) = BoxedVal (Foreign (WrapMutableByteArray m))
  encodeVal (PinnedOut b) = BoxedVal (Foreign (WrapBorrowed b))

  readAtIndex stk i =
    bpeekOff stk i >>= \case
      Foreign (WrapMutableByteArray m) -> pure (PinnedHeap m)
      Foreign (WrapBorrowed b) -> pure (PinnedOut b)
      c -> foreignConventionError "PinnedByteArray" (BoxedVal c)
  writeBack stk =
    bpoke stk . \case
      PinnedHeap m -> Foreign (WrapMutableByteArray m)
      PinnedOut b -> Foreign (WrapBorrowed b)

instance ForeignConvention Foreign where
  decodeVal (BoxedVal (Foreign f)) = pure f
  decodeVal v = foreignConventionError "Foreign" v
  encodeVal f = BoxedVal (Foreign f)

  readAtIndex stk i =
    bpeekOff stk i >>= \case
      Foreign f -> pure f
      c -> foreignConventionError "Foreign" (BoxedVal c)
  writeBack stk f = bpoke stk (Foreign f)

toPermissions :: (Bool, Bool, Bool, Bool) -> Permissions
toPermissions (r, w, e, s) =
  emptyPermissions
    & setOwnerReadable r
    & setOwnerWritable w
    & setOwnerExecutable e
    & setOwnerSearchable s

fromPermissions :: Permissions -> (Bool, Bool, Bool, Bool)
fromPermissions permissions = (readable permissions, writable permissions, executable permissions, searchable permissions)

instance ForeignConvention Permissions where
  decodeVal = fmap toPermissions . decodeVal
  encodeVal = encodeVal . fromPermissions

  readAtIndex stk = fmap toPermissions . readAtIndex stk
  writeBack stk = writeBack stk . fromPermissions

instance (ForeignConvention a) => ForeignConvention [a] where
  decodeVal (BoxedVal (ListC sq)) =
    traverse decodeVal (toList sq)
  decodeVal v = foreignConventionError "List" v

  encodeVal l =
    BoxedVal . ListC . Sq.fromList $ encodeVal <$> l

  readAtIndex stk i = traverse decodeVal . toList =<< peekOffS stk i

  writeBack stk sq = pokeS stk . Sq.fromList $ encodeVal <$> sq

instance {-# OVERLAPPABLE #-} (BuiltinForeign b) => ForeignConvention b where
  decodeVal = decodeBuiltin
  encodeVal = encodeBuiltin
  readAtIndex = readBuiltinAt
  writeBack = writeBuiltin

  readsAt stk (VArg1 i) = readAtIndex stk i
  readsAt _ args = readsAtError argname args
    where
      Tagged name = builtinName @b
      argname = "one " ++ name ++ " argument"

-- Replacing Functions/Data Types
--
-- Below are mappings that replace unison definitions with direct
-- implementations in the interpreter. It is possible both to
-- replace data types and to replace functions with custom
-- implementations.
--
-- For data types, they will presumably be replaced by analogous
-- builtin types represented as wrapped 'foreign' values. For
-- instance, below the unison Map is replaced with Maps from the
-- containers library. To do this, the following steps are
-- necessary:
--
--   1. Create a builtin reference for the foreign type. See e.g.
--      `hmapRef` from the Map example. Note that it is _not_
--      necessary to add these to e.g. `Unison.Builtin`, because
--      they are not intended to be visible to unison users, just
--      implementation details.
--   2. Create new foreign function cases corresponding to the
--      unison type's constructors. These should take the same
--      arguments and produce the builtin value. Adding the cases
--      to the ForeignFunc type will trigger errors where you need
--      to supply implementations and such.
--   3. Add these foreign functions to the `pseudoConstructors`
--      mapping below. This maps the unison reference of the type
--      to be replaced to a mapping from its constructor tags to
--      their replacements. You may need to add the unison type
--      definition to the `Unison.Builtin.Decls` module to arrange
--      for this.
--   4. In the `dataBranch` function in `Unison.Runtime.Machine`,
--      add cases that make the wrapped builtin value behave like a
--      data type.
--   5. In `formDataReplaced` in `Unison.Runtime.Stack`, add cases
--      for building the builtin type when reifying the unison
--      data.
--   6. In `reflectValue` in `Unison.Runtime.Machine`, add a case
--      that reflects the builtin values as values of the original
--      unison type. These last two steps ensure that sending
--      values between machines doesn't need to know anything about
--      replacements.
--   7. Implement `Eq` and `Ord` cases for the builtin values in the
--      `Foreign` instances in `Unison.Runtime.Stack`.
--   8. Add a case in `Unison.Runtime.Decompile` to decompile the
--      builtin values as the original unison values.
--
-- With these steps done, the unison data type will be implemented
-- with the builtin values behind the scenes. In my testing, this
-- didn't seem to perform much worse than the unison data types
-- when running unison code, so this can be done without slowing
-- down pure unison functions much.
--
--
-- To replace unison _functions_, follow these steps:
--
--   1. Create a new foreign function case for the function you
--      want to replace. It is _not_ necessary to add to
--      `Unison.Builtin`, because they shouldn't be visible to the
--      user. Adding the case will give errors where it's necessary
--      for you to add implementations and such.
--   2. Add `declareForeign` statements in `Unison.Runtime.Builtin`
--      for your new foreign functions. These do not cause the
--      functions to be visible to users, but they make the runtime
--      aware of them.
--   3. Add your foreign function to the `functionReplacementList`
--      below. This requires that you find the _runtime hash_ of
--      the function you want to replace, in base32hex. You can
--      find this information using the @unison/internal library,
--      by calling:
--
--        Reference.toText (Reference.fromTermLink! (termLink ...))
--
-- Note: in the last step, pay special attention to the reference.
-- If it is _not_ just a string of base32 letters/numbers, and
-- instead ends with something like `.N`, then the reference is
-- part of a mutually recursive binding group, and it is not the
-- primary member of the group. The code below assumes that all
-- replacements _are_ the primary member of the group, so the code
-- needs to be augmented if this is ever not the case. Contact Dan
-- if you run into this.
--
-- With these steps done, any calls to the unison function should
-- instead execute the builtin, hopefully with significantly
-- improved performance.
--
-- It is not necessarily the case that all types involved need to
-- be replaced to replace a function. It should be possible to
-- replace a function by acting directly on the unison
-- representation of the arguments. This would involve taking `Val`
-- arguments to the foreign function and matching on the `Closure`
-- cases and so on. This might not be pleasant, however.

-- Empty when the `Map` type is not replaced (`mapReplaced`).
pseudoConstructors :: Map Reference (Map TT.CTag ForeignFunc)
pseudoConstructors
  | mapReplaced =
      Map.singleton Ty.mapRef $
        Map.fromList
          [ (fromIntegral Ty.mapTip, Map_tip),
            (fromIntegral Ty.mapBin, Map_bin)
          ]
  | otherwise = Map.empty

-- The tag on each entry says whether it is applied when the JIT is on
-- (see JIT.Config.ReplacementUse); with the JIT off every entry is. The
-- functions on `Map`, `Set` and `Multimap` take and return the replaced
-- type, so their tag is `mapFamily` (Unison.Runtime.Stack), decided with
-- the type. The others were decided one by one by measurement, recorded
-- in JIT/benchmarks/2026-10-11-replacements.md.
functionReplacementList :: [(TS.Text, Pos, ForeignFunc, JIT.ReplacementUse)]
functionReplacementList =
  [ ( "03hqp8knrcgdc733mitcunjlug4cpi9headkggu8h9d87nfgneo6e",
      0,
      Map_insert,
      mapFamily
    ),
    ( "03g44bb2bp3g5eld8eh07g6e8iq7oiqiplapeb6jerbs7ee3icq9s",
      0,
      Map_lookup,
      mapFamily
    ),
    ( "005mc1fq7ojq72c238qlm2rspjgqo2furjodf28icruv316odu6du",
      0,
      Map_fromList,
      mapFamily
    ),
    ( "01qqpul0ttlgjhr5i2gtmdr2uarns2hbtnjpipmk1575ipkrlug42",
      0,
      Map_union,
      mapFamily
    ),
    ( "00c363e340il8q0fai6peiv3586o931nojj98qfek09hg1tjkm9ma",
      0,
      Map_intersect,
      mapFamily
    ),
    ( "03pjq0jijrr7ebf6s3tuqi4d5hi5mrv19nagp7ql2j9ltm55c32ek",
      0,
      Map_toList,
      mapFamily
    ),
    ( "03putoun7i5n0lhf8iu990u9p08laklnp668i170dka2itckmadlq",
      0,
      Multimap_fromList,
      mapFamily
    ),
    ( "03q6giac0qlva6u4mja29tr7mv0jqnsugk8paibatdrns8lhqqb92",
      0,
      Set_fromList,
      mapFamily
    ),
    ( "03362vaalqq28lcrmmsjhha637is312j01jme3juj980ugd93up28",
      0,
      Set_union,
      mapFamily
    ),
    ( "01lm6ejo31na1ti6u85bv0klliefll7q0c0da2qnefvcrq1l8rlqe",
      0,
      Set_intersect,
      mapFamily
    ),
    ( "01p7ot36tg62na408mnk1psve6rc7fog30gv6n7thkrv6t3na2gdm",
      0,
      Set_toList,
      mapFamily
    ),
    ( "03c559iihi2vj0qps6cln48nv31ajup2srhas4pd05b9k46ds8jvk",
      0,
      Map_eq,
      mapFamily
    ),
    ( "01f446li3b0j5gcnj7fa99jfqir43shs0jqu779oo0npb7v8d3v22",
      0,
      List_range,
      JIT.InterpreterOnly
    ),
    ( "00jh7o3l67okqqalho1sqgl4ei9n2sdhrpqobgkf7j390v4e938km",
      0,
      List_sort,
      JIT.Always
    ),
    ( "02n2eflppo81c4ako71f2ji347ljf1qoiij08q8tbid1p4k3n62k0",
      1,
      Json_toText,
      JIT.Always
    ),
    ( "02d659vubpd4m2cqbupec8qg3jpdfkgotpqtera3hh72bc3b9o6m6",
      0,
      Json_unconsText,
      JIT.Always
    ),
    ( "01pl56v6v0n2labp71cp6darcbftlj7d4h9t718mkfpj6lc905ro4",
      0,
      Json_tryUnconsText,
      JIT.Always
    ),
    ( "00g26ic9p19nioms4innabb2lth4c8dvvi83lualqdnfua4dvngfe",
      0,
      Bytes_read,
      JIT.Always
    ),
    ( "03r6sk30dj5v0v0bk9bnpvh27io7aq9na6mjnepq129vilf757fag",
      0,
      Bytes_read16le,
      JIT.Always
    ),
    ( "01fvfsabpu0vmp7tjlj6d9kupl9scoh3fn8cajl1gu9jc6nn977c2",
      0,
      Bytes_read16be,
      JIT.Always
    ),
    ( "01q8h5knrvg7943q70i34m7hqh7sif5lc35b0p2ld7f3rqe92h1cm",
      0,
      Bytes_read32le,
      JIT.Always
    ),
    ( "01vq0d62hiiljdh7ff1ui9nbs7tk7nte22kdisimeqsojakovv06g",
      0,
      Bytes_read32be,
      JIT.Always
    ),
    ( "017fgcg3nje9visijeebaafetbv614orqn7ncc684kcifa11qsi5u",
      0,
      Bytes_read64le,
      JIT.Always
    ),
    ( "036e5hmgb1hi689v6ptmmogtq128ofuj3n8oa1ij6huiv3qa4ovqu",
      0,
      Bytes_read64be,
      JIT.Always
    )
  ]

-- Note: using index 0 right now. Generalize if ever replacing
-- part of a mutually recursive group.
process :: (TS.Text, Pos, ForeignFunc) -> (Reference, Reference)
process (str, pos, ff) = case derivedBase32Hex str pos of
  Nothing -> error $ "Could not create reference for " ++ sname
  Just r -> (r, Builtin name)
  where
    name = foreignFuncBuiltinName ff
    sname = TS.unpack name

-- | Element @i@ of a packed array as a value, unchecked.
primRead :: P.MPrimArr -> Int -> IO Val
primRead a i =
  P.kind a >>= \case
    P.Floats -> (\w -> Val (fromIntegral w) floatTypeTag) <$> P.getElem a i
    P.Ints -> IntVal . fromIntegral <$> P.getElem a i
    P.Nats -> NatVal <$> P.getElem a i
    P.Bits -> BoolVal <$> P.readBit a i
{-# INLINE primRead #-}

-- | How many bits an element is stored in: 1 for a Boolean.
primBits :: P.Kind -> P.Width -> Word64
primBits P.Bits _ = 1
primBits _ w = fromIntegral (P.widthBits w)

-- | The width of so many bits, if the kind's elements can be stored in
-- it.
primWidth :: P.Kind -> Word64 -> Maybe P.Width
primWidth P.Bits 1 = Just P.W64
primWidth P.Bits _ = Nothing
primWidth k bits = case P.widthOfBits bits of
  Just w | P.validWidth k w -> Just w
  _ -> Nothing

-- | An array from its elements' bytes, each element so many bits, the
-- least significant byte first.
-- | The failure of a Floats array from 8-bit Nats: there are no 8-bit
-- Floats.
eightBitFloats :: Text -> Failure
eightBitFloats name = F.Failure Ty.arrayFailureRef (name <> ": there are no 8-bit Floats") (natValue 8)

-- | @count@ Nats of the width from byte @offset@ of a pinned buffer,
-- sharing its bytes.
pinnedNats :: Text -> P.Width -> (Pinned, Word64, Word64) -> IO (Either Failure P.MPrimArr)
pinnedNats name w (buf, off, count) = do
  size <- fromIntegral @Int @Word64 <$> pinnedSize buf
  let b = fromIntegral (P.widthBytes w) :: Word64
  if
    | off `mod` b /= 0 ->
        pure (Left (F.Failure Ty.arrayFailureRef (name <> ": the offset isn't a multiple of the element's size") (natValue off)))
    | off > size || count > (size - off) `div` b ->
        pure (Left (F.Failure Ty.arrayFailureRef (name <> ": the elements run past the end of the buffer") (natValue count)))
    | otherwise -> withPinnedPtr buf \p -> do
        let at = p `plusPtr` fromIntegral off
        Right <$> case buf of
          PinnedHeap m -> P.newView P.Nats w (fromIntegral count) at m
          PinnedOut o -> P.newView P.Nats w (fromIntegral count) at (bKeep o)

primOfBytes :: Text -> P.Kind -> (Word64, PA.ByteArray) -> IO (Either Failure P.PrimArr)
primOfBytes name k (bits, bs) = case primWidth k bits of
  Nothing -> pure (Left (F.Failure Ty.arrayFailureRef (name <> ": the elements can't be stored in that many bits") (natValue bits)))
  Just w ->
    P.fromBytesLE k w bs <&> \case
      Just a -> Right a
      Nothing -> Left (F.Failure Ty.arrayFailureRef (name <> ": the length isn't a multiple of the element's bytes") (natValue (fromIntegral (PA.sizeofByteArray bs))))

-- | Nats from bytes, 8 to each; a failure for a length that isn't a
-- multiple of 8.
wordsOfBytes :: Text -> Bool -> Bytes.Bytes -> IO (Either Failure P.PrimArr)
wordsOfBytes name big b =
  P.fromWordBytes big (Bytes.toByteString b) <&> \case
    Just a -> Right a
    Nothing -> Left (F.Failure Ty.arrayFailureRef (name <> ": the length isn't a multiple of 8") (natValue (fromIntegral (Bytes.size b))))

primFromList :: P.Kind -> USeq -> IO P.PrimArr
primFromList k vs = do
  a <- P.new k (length vs)
  sequence_ [primWrite a i v | (i, v) <- zip [0 ..] (toList vs)]
  P.unsafeFreeze a

primWrite :: P.MPrimArr -> Int -> Val -> IO ()
primWrite a i v =
  P.kind a >>= \case
    P.Bits -> P.writeBit a i (primWord P.Bits v /= 0)
    k -> P.putElem a i (primWord k v)
{-# INLINE primWrite #-}

-- | The word a value is stored as: its unboxed bits for a Float, Int or
-- Nat (a Float's are its IEEE bits), 0 or 1 for a Boolean.
primWord :: P.Kind -> Val -> Word64
primWord P.Bits v = case v of
  BoolVal b -> if b then 1 else 0
  _ -> error "MutablePrimitiveArray: expected a Boolean"
primWord _ v = fromIntegral (getUnboxedVal v)
{-# INLINE primWord #-}

-- | a * b + c with one rounding (C99 fma, which is correctly rounded).
foreign import ccall unsafe "math.h fma"
  c_fma :: Double -> Double -> Double -> Double

-- | A foreign function of any number of arguments, given as values; a
-- @Left@ result raises.
mkForeignVals :: ([Val] -> IO (Either Failure Val)) -> Args -> Stack -> IO (Bool, Stack)
mkForeignVals f args stk = do
  vs <- traverse (peekOff stk) (argsToLists args)
  r <- f vs
  stk <- bump stk
  case r of
    Left e -> (True, stk) <$ writeBack stk e
    Right v -> (False, stk) <$ poke stk v

dv :: (ForeignConvention a) => Val -> IO a
dv = decodeVal

unitResult :: IO (Ops.Check ()) -> IO (Either Failure Val)
unitResult m = fmap (const unitValue) <$> (Ops.runCheck =<< m)

natResult :: IO (Ops.Check Word64) -> IO (Either Failure Val)
natResult m = fmap NatVal <$> (Ops.runCheck =<< m)

loopNode :: G.Op Val -> IO (Either Failure Val)
loopNode op = do
  Right . BoxedVal . wrapBuiltin <$> G.node op

loopArity :: String -> [Val] -> IO a
loopArity name vs =
  throwIO $ Panic ("Loop." <> name <> ": wrong number of arguments: " <> show (length vs)) Nothing

primArity :: String -> [Val] -> IO a
primArity name vs =
  throwIO $ Panic ("MutablePrimitiveArray." <> name <> ": wrong number of arguments: " <> show (length vs)) Nothing

-- | One of the sorting family: its arguments are arrays and Nats.
primSortForeign :: Text -> Ops.SortOp -> Args -> Stack -> IO (Bool, Stack)
primSortForeign name op = mkForeignVals \vs -> do
  args <- traverse arg vs
  r <- Ops.runCheck (Ops.sortOp name op args)
  pure $ case op of
    _ | op `elem` [Ops.MinIndex, Ops.MaxIndex] -> NatVal <$> r
    _ -> unitValue <$ r
  where
    arg v = case v of
      BoxedVal (Foreign (WrapMutablePrimArray a)) -> pure (Left a)
      _ -> Right <$> decodeVal v

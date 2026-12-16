module Unison.Runtime.Foreign.Function.Type
  ( ForeignFunc (..),
    foreignFuncBuiltinName,
  )
where

import Data.Text (Text)

-- | Enum representing every foreign call.
data ForeignFunc
  = IO_UDP_clientSocket_impl_v1
  | IO_UDP_UDPSocket_recv_impl_v1
  | IO_UDP_UDPSocket_send_impl_v1
  | IO_UDP_UDPSocket_close_impl_v1
  | IO_UDP_ListenSocket_close_impl_v1
  | IO_UDP_UDPSocket_toText_impl_v1
  | IO_UDP_serverSocket_impl_v1
  | IO_UDP_ListenSocket_toText_impl_v1
  | IO_UDP_ListenSocket_recvFrom_impl_v1
  | IO_UDP_ClientSockAddr_toText_v1
  | IO_UDP_ListenSocket_sendTo_impl_v1
  | IO_openFile_impl_v3
  | IO_closeFile_impl_v3
  | IO_isFileEOF_impl_v3
  | IO_isFileOpen_impl_v3
  | IO_getEcho_impl_v1
  | IO_ready_impl_v1
  | IO_getChar_impl_v1
  | IO_isSeekable_impl_v3
  | IO_seekHandle_impl_v3
  | IO_handlePosition_impl_v3
  | IO_getBuffering_impl_v3
  | IO_setBuffering_impl_v3
  | IO_setEcho_impl_v1
  | IO_getLine_impl_v1
  | IO_getBytes_impl_v3
  | IO_getSomeBytes_impl_v1
  | IO_putBytes_impl_v3
  | IO_fillBuf_impl_v1
  | IO_putBuf_impl_v1
  | IO_getBufSome_impl_v1
  | IO_systemTime_impl_v3
  | IO_systemTimeMicroseconds_v1
  | Clock_internals_monotonic_v1
  | Clock_internals_realtime_v1
  | Clock_internals_processCPUTime_v1
  | Clock_internals_threadCPUTime_v1
  | Clock_internals_sec_v1
  | Clock_internals_nsec_v1
  | Clock_internals_systemTimeZone_v1
  | IO_getTempDirectory_impl_v3
  | IO_createTempDirectory_impl_v3
  | IO_getCurrentDirectory_impl_v3
  | IO_setCurrentDirectory_impl_v3
  | IO_fileExists_impl_v3
  | IO_getEnv_impl_v1
  | IO_getArgs_impl_v1
  | IO_isDirectory_impl_v3
  | IO_createDirectory_impl_v3
  | IO_removeDirectory_impl_v3
  | IO_renameDirectory_impl_v3
  | IO_directoryContents_impl_v3
  | IO_removeFile_impl_v3
  | IO_renameFile_impl_v3
  | IO_getFileTimestamp_impl_v3
  | IO_getFileSize_impl_v3
  | IO_getFilePermissions_impl_v1
  | IO_setFilePermissions_impl_v1
  | IO_serverSocket_impl_v3
  | Socket_toText
  | Handle_toText
  | ThreadId_toText
  | IO_socketPort_impl_v3
  | IO_listen_impl_v3
  | IO_clientSocket_impl_v3
  | IO_closeSocket_impl_v3
  | IO_socketAccept_impl_v3
  | IO_socketSend_impl_v3
  | IO_socketReceive_impl_v3
  | IO_socketSendBuf_impl_v1
  | IO_socketReceiveBuf_impl_v1
  | IO_kill_impl_v3
  | IO_delay_impl_v3
  | IO_stdHandle
  | IO_process_call
  | IO_process_start
  | IO_process_kill
  | IO_process_wait
  | IO_process_exitCode
  | MVar_new
  | MVar_newEmpty_v2
  | MVar_take_impl_v3
  | MVar_tryTake
  | MVar_put_impl_v3
  | MVar_tryPut_impl_v3
  | MVar_swap_impl_v3
  | MVar_isEmpty
  | MVar_read_impl_v3
  | MVar_tryRead_impl_v3
  | Char_toText
  | Text_repeat
  | Text_reverse
  | Text_toUppercase
  | Text_toLowercase
  | Text_toUtf8
  | Text_fromUtf8_impl_v3
  | Tls_ClientConfig_default
  | Tls_ServerConfig_default
  | Tls_ClientConfig_certificates_set
  | Tls_ClientConfig_certificates_get
  | Tls_ClientConfig_alpn_set
  | Tls_ServerConfig_alpn_set
  | Tls_negotiatedProtocol
  | Tls_ClientConfig_validation_disableHostNameValidation
  | Tls_ClientConfig_validation_disableCertificateValidation
  | Tls_ServerConfig_certificates_set
  | Tls_ServerConfig_certificates_get
  | TVar_new
  | TVar_read
  | TVar_write
  | TVar_newIO
  | TVar_readIO
  | TVar_swap
  | STM_retry
  | Promise_new
  | Promise_read
  | Promise_tryRead
  | Promise_write
  | Tls_newClient_impl_v3
  | Tls_newServer_impl_v3
  | Tls_handshake_impl_v3
  | Tls_send_impl_v3
  | Tls_decodeCert_impl_v3
  | Tls_encodeCert
  | Tls_decodePrivateKey
  | Tls_encodePrivateKey
  | Tls_receive_impl_v3
  | Tls_terminate_impl_v3
  | Code_validateLinks
  | Code_dependencies
  | Code_serialize
  | Code_serialize_versioned
  | Code_deserialize
  | Code_display
  | Value_dependencies
  | Value_serialize
  | Value_serialize_versioned
  | Value_deserialize
  | Crypto_HashAlgorithm_Sha3_512
  | Crypto_HashAlgorithm_Sha3_256
  | Crypto_HashAlgorithm_Sha2_512
  | Crypto_HashAlgorithm_Sha2_256
  | Crypto_HashAlgorithm_Sha1
  | Crypto_HashAlgorithm_Blake2b_512
  | Crypto_HashAlgorithm_Blake2b_256
  | Crypto_HashAlgorithm_Blake2s_256
  | Crypto_HashAlgorithm_Md5
  | Crypto_hashBytes
  | Crypto_hmacBytes
  | Crypto_hash
  | Crypto_hmac
  | Crypto_Argon2_HashRaw
  | Crypto_Argon2_VerifyRaw
  | Crypto_P256_publicKey_impl
  | Crypto_P256_signSha256_impl
  | Crypto_P256_verifySha256_impl
  | Crypto_Ed25519_sign_impl
  | Crypto_Ed25519_verify_impl
  | Crypto_Rsa_sign_impl
  | Crypto_Rsa_verify_impl
  | Universal_murmurHash
  | IO_randomBytes
  | Bytes_zlib_compress
  | Bytes_gzip_compress
  | Bytes_zstd_compress
  | Bytes_zlib_decompress
  | Bytes_gzip_decompress
  | Bytes_zstd_decompress
  | Bytes_toBase16
  | Bytes_toBase32
  | Bytes_toBase64
  | Bytes_toBase64UrlUnpadded
  | Bytes_fromBase16
  | Bytes_fromBase32
  | Bytes_fromBase64
  | Bytes_fromBase64UrlUnpadded
  | Bytes_decodeNat64be
  | Bytes_decodeNat64le
  | Bytes_decodeNat32be
  | Bytes_decodeNat32le
  | Bytes_decodeNat16be
  | Bytes_decodeNat16le
  | Bytes_encodeNat64be
  | Bytes_encodeNat64le
  | Bytes_encodeNat32be
  | Bytes_encodeNat32le
  | Bytes_encodeNat16be
  | Bytes_encodeNat16le
  | MutableArray_copyTo_force
  | MutableByteArray_copyTo_force
  | ImmutableArray_copyTo_force
  | ImmutableArray_size
  | MutableArray_size
  | ImmutableByteArray_size
  | MutableByteArray_size
  | ImmutableByteArray_copyTo_force
  | MutableArray_read
  | MutableByteArray_read8
  | MutableByteArray_read16be
  | MutableByteArray_read24be
  | MutableByteArray_read32be
  | MutableByteArray_read40be
  | MutableByteArray_read64be
  | MutableByteArray_read16le
  | MutableByteArray_read24le
  | MutableByteArray_read32le
  | MutableByteArray_read40le
  | MutableByteArray_read64le
  | MutableArray_write
  | MutableByteArray_write8
  | MutableByteArray_write16be
  | MutableByteArray_write32be
  | MutableByteArray_write64be
  | MutableByteArray_write16le
  | MutableByteArray_write32le
  | MutableByteArray_write64le
  | ImmutableArray_read
  | ImmutableByteArray_read8
  | ImmutableByteArray_read16be
  | ImmutableByteArray_read24be
  | ImmutableByteArray_read32be
  | ImmutableByteArray_read40be
  | ImmutableByteArray_read64be
  | ImmutableByteArray_read16le
  | ImmutableByteArray_read24le
  | ImmutableByteArray_read32le
  | ImmutableByteArray_read40le
  | ImmutableByteArray_read64le
  | MutableByteArray_freeze_force
  | MutableArray_freeze_force
  | MutableByteArray_freeze
  | MutableArray_freeze
  | MutableByteArray_length
  | ImmutableByteArray_length
  | ImmutableByteArray_toBytes
  | ImmutableByteArray_fromBytes
  | PinnedByteArray_cast
  | IO_array
  | IO_arrayOf
  | IO_bytearray
  | IO_bytearrayOf
  | IO_pinnedByteArray
  | IO_pinnedByteArrayOf
  | Scope_array
  | Scope_arrayOf
  | Scope_bytearray
  | Scope_bytearrayOf
  | Scope_pinnedByteArray
  | Scope_pinnedByteArrayOf
  | Text_patterns_literal
  | Text_patterns_digit
  | Text_patterns_letter
  | Text_patterns_space
  | Text_patterns_punctuation
  | Text_patterns_anyChar
  | Text_patterns_eof
  | Text_patterns_charRange
  | Text_patterns_notCharRange
  | Text_patterns_charIn
  | Text_patterns_notCharIn
  | Pattern_many
  | Pattern_many_corrected
  | Pattern_capture
  | Pattern_captureAs
  | Pattern_join
  | Pattern_or
  | Pattern_lookahead
  | Pattern_negativeLookahead
  | Pattern_replicate
  | Pattern_run
  | Pattern_isMatch
  | Char_Class_any
  | Char_Class_not
  | Char_Class_and
  | Char_Class_or
  | Char_Class_range
  | Char_Class_anyOf
  | Char_Class_alphanumeric
  | Char_Class_upper
  | Char_Class_lower
  | Char_Class_whitespace
  | Char_Class_control
  | Char_Class_printable
  | Char_Class_mark
  | Char_Class_number
  | Char_Class_punctuation
  | Char_Class_symbol
  | Char_Class_separator
  | Char_Class_letter
  | Char_Class_is
  | Text_patterns_char
  | Text_patterns_lookbehind1
  | Text_patterns_negativeLookbehind1
  | Map_tip
  | Map_bin
  | Map_insert
  | Map_lookup
  | Map_fromList
  | Map_eq
  | Map_union
  | Map_intersect
  | Map_toList
  | List_range
  | List_sort
  | Multimap_fromList
  | Set_fromList
  | Set_union
  | Set_intersect
  | Set_toList
  | Json_toText
  | Json_unconsText
  | Json_tryUnconsText
  | Integer_fromText
  | Integer_unsafeFromText
  | Integer_toText
  | Integer_fromInt
  | Integer_toInt
  | Integer_add
  | Integer_sub
  | Integer_mul
  | Integer_div
  | Integer_mod
  | Integer_pow
  | Integer_shl
  | Integer_shr
  | Integer_and
  | Integer_or
  | Integer_xor
  | Integer_eq
  | Integer_lt
  | Integer_le
  | Integer_gt
  | Integer_ge
  | Integer_neg
  | Integer_abs
  | Integer_signum
  | Integer_toFloat
  | Integer_popCount
  | Integer_truncate0
  | Integer_isEven
  | Integer_isOdd
  | Natural_fromText
  | Natural_unsafeFromText
  | Natural_toText
  | Natural_fromNat
  | Natural_toNat
  | Natural_toFloat
  | Natural_add
  | Natural_sub
  | Natural_mul
  | Natural_div
  | Natural_mod
  | Natural_pow
  | Natural_shl
  | Natural_shr
  | Natural_and
  | Natural_or
  | Natural_xor
  | Natural_eq
  | Natural_lt
  | Natural_le
  | Natural_gt
  | Natural_ge
  | Natural_popCount
  | Natural_isEven
  | Natural_isOdd
  | Universal_murmurHashUntyped
  | FFI_openDLL
  | FFI_int64
  | FFI_int32
  | FFI_int16
  | FFI_int8
  | FFI_uint64
  | FFI_uint32
  | FFI_uint16
  | FFI_uint8
  | FFI_double
  | FFI_float
  | FFI_void
  | FFI_ptr
  | FFI_pinnedByteArray
  | FFI_base
  | FFI_baseIO
  | FFI_arr
  | FFI_getDLLSym
  | FFI_getDLLSymPtr
  | Bytes_read
  | Bytes_read16be
  | Bytes_read16le
  | Bytes_read32be
  | Bytes_read32le
  | Bytes_read64be
  | Bytes_read64le
  | FFI_Ptr_Int8_allocate
  | FFI_Ptr_Int16_allocate
  | FFI_Ptr_Int32_allocate
  | FFI_Ptr_Int_allocate
  | FFI_Ptr_Nat8_allocate
  | FFI_Ptr_Nat16_allocate
  | FFI_Ptr_Nat32_allocate
  | FFI_Ptr_Nat_allocate
  | FFI_Ptr_Float32_allocate
  | FFI_Ptr_Float_allocate
  | FFI_Ptr_Int8_get
  | FFI_Ptr_Int16_get
  | FFI_Ptr_Int32_get
  | FFI_Ptr_Int_get
  | FFI_Ptr_Nat8_get
  | FFI_Ptr_Nat16_get
  | FFI_Ptr_Nat32_get
  | FFI_Ptr_Nat_get
  | FFI_Ptr_Float32_get
  | FFI_Ptr_Float_get
  | FFI_Ptr_Int8_getAt
  | FFI_Ptr_Int16_getAt
  | FFI_Ptr_Int32_getAt
  | FFI_Ptr_Int_getAt
  | FFI_Ptr_Nat8_getAt
  | FFI_Ptr_Nat16_getAt
  | FFI_Ptr_Nat32_getAt
  | FFI_Ptr_Nat_getAt
  | FFI_Ptr_Float32_getAt
  | FFI_Ptr_Float_getAt
  | FFI_Ptr_Int8_set
  | FFI_Ptr_Int16_set
  | FFI_Ptr_Int32_set
  | FFI_Ptr_Int_set
  | FFI_Ptr_Nat8_set
  | FFI_Ptr_Nat16_set
  | FFI_Ptr_Nat32_set
  | FFI_Ptr_Nat_set
  | FFI_Ptr_Float32_set
  | FFI_Ptr_Float_set
  | FFI_Ptr_Int8_setAt
  | FFI_Ptr_Int16_setAt
  | FFI_Ptr_Int32_setAt
  | FFI_Ptr_Int_setAt
  | FFI_Ptr_Nat8_setAt
  | FFI_Ptr_Nat16_setAt
  | FFI_Ptr_Nat32_setAt
  | FFI_Ptr_Nat_setAt
  | FFI_Ptr_Float32_setAt
  | FFI_Ptr_Float_setAt
  | FFI_Ptr_Ptr_allocate
  | FFI_Ptr_Ptr_get
  | FFI_Ptr_Ptr_set
  | FFI_Ptr_Ptr_getAt
  | FFI_Ptr_Ptr_setAt
  | FFI_Ptr_free
  | PinnedByteArray_contents
  | FFI_Ptr_null
  | FFI_ForeignPtr_new_foreign
  | FFI_ForeignPtr_addCFinalizer
  | FFI_ForeignPtr_unsafeContents
  | FFI_ForeignPtr_Int8_allocate
  | FFI_ForeignPtr_Int16_allocate
  | FFI_ForeignPtr_Int32_allocate
  | FFI_ForeignPtr_Int_allocate
  | FFI_ForeignPtr_Nat8_allocate
  | FFI_ForeignPtr_Nat16_allocate
  | FFI_ForeignPtr_Nat32_allocate
  | FFI_ForeignPtr_Nat_allocate
  | FFI_ForeignPtr_Float32_allocate
  | FFI_ForeignPtr_Float_allocate
  | FFI_ForeignPtr_Ptr_allocate
  | IO_signal_available
  | IO_signal_subscribe
  | IO_signal_Subscription_await
  | IO_signal_Subscription_close
  | -- Append new entries: the Enum values are used in serialized code.
    FFI_Spec_variadic
  | FFI_funcType
  | FFI_freeCallback
  | MutablePrimitiveArray_Floats_Scope_new
  | MutablePrimitiveArray_Ints_Scope_new
  | MutablePrimitiveArray_Nats_Scope_new
  | MutablePrimitiveArray_Bits_Scope_new
  | MutablePrimitiveArray_size
  | MutablePrimitiveArray_read
  | MutablePrimitiveArray_write
  | MutablePrimitiveArray_copyTo
  | MutablePrimitiveArray_fill
  | MutablePrimitiveArray_freeze
  | MutablePrimitiveArray_Scope_thaw
  | MutablePrimitiveArray_unsafeFreeze
  | MutablePrimitiveArray_Scope_unsafeThaw
  | MutablePrimitiveArray_Bits_count
  | Float_mulAdd
  | PrimitiveArray_Floats_fromList
  | PrimitiveArray_Ints_fromList
  | PrimitiveArray_Nats_fromList
  | PrimitiveArray_Bits_fromList
  | PrimitiveArray_toList
  | PrimitiveArray_size
  | PrimitiveArray_Floats_toRepresentation
  | PrimitiveArray_Floats_fromRepresentation
  | PrimitiveArray_Ints_toRepresentation
  | PrimitiveArray_Ints_fromRepresentation
  | PrimitiveArray_Nats_fromBytes64be
  | PrimitiveArray_Nats_fromBytes64le
  | Bytes_fromNats64be
  | Bytes_fromNats64le
  | PrimitiveArray_read
  | MutablePrimitiveArray_internal_read
  | MutablePrimitiveArray_internal_write
  | MutablePrimitiveArray_internal_newLike
  | MutablePrimitiveArray_compress
  | MutablePrimitiveArray_gather
  | MutablePrimitiveArray_gatherOr
  | MutablePrimitiveArray_Bits_indices
  | MutablePrimitiveArray_Nats_range
  | MutablePrimitiveArray_Floats_sort
  | MutablePrimitiveArray_Floats_matrixMultiply
  | MutablePrimitiveArray_Floats_sort_descending
  | MutablePrimitiveArray_Floats_sort_indices
  | MutablePrimitiveArray_Floats_sort_descending_indices
  | MutablePrimitiveArray_Floats_min_index
  | MutablePrimitiveArray_Floats_max_index
  | MutablePrimitiveArray_Floats_search_indices
  | MutablePrimitiveArray_Floats_smallest_indices
  | MutablePrimitiveArray_Floats_largest_indices
  | MutablePrimitiveArray_Ints_sort
  | MutablePrimitiveArray_Ints_sort_descending
  | MutablePrimitiveArray_Ints_sort_indices
  | MutablePrimitiveArray_Ints_sort_descending_indices
  | MutablePrimitiveArray_Ints_min_index
  | MutablePrimitiveArray_Ints_max_index
  | MutablePrimitiveArray_Ints_search_indices
  | MutablePrimitiveArray_Ints_smallest_indices
  | MutablePrimitiveArray_Ints_largest_indices
  | MutablePrimitiveArray_Nats_sort
  | MutablePrimitiveArray_Nats_sort_descending
  | MutablePrimitiveArray_Nats_sort_indices
  | MutablePrimitiveArray_Nats_sort_descending_indices
  | MutablePrimitiveArray_Nats_min_index
  | MutablePrimitiveArray_Nats_max_index
  | MutablePrimitiveArray_Nats_search_indices
  | MutablePrimitiveArray_Nats_smallest_indices
  | MutablePrimitiveArray_Nats_largest_indices
  | MutablePrimitiveArray_Bits_sort
  | MutablePrimitiveArray_Bits_sort_descending
  | MutablePrimitiveArray_Bits_sort_indices
  | MutablePrimitiveArray_Bits_sort_descending_indices
  | MutablePrimitiveArray_Bits_min_index
  | MutablePrimitiveArray_Bits_max_index
  | MutablePrimitiveArray_Bits_search_indices
  | MutablePrimitiveArray_Bits_smallest_indices
  | MutablePrimitiveArray_Bits_largest_indices
  | Loop_scalar
  | Loop_expand
  | Loop_index
  | Loop_read
  | Loop_map
  | Loop_zipWith
  | Loop_alignWith
  | Loop_somes
  | Loop_filter
  | Loop_takeThrough
  | Loop_nats
  | Loop_scan
  | Loop_scanLeft
  | Loop_broadcast
  | Loop_spread
  | Loop_reduce
  | Loop_foldLeft
  | Loop_collectBoxed
  | Loop_Sink_into
  | Loop_Sink_scatterWith
  | Loop_Sink_collect
  | Loop_Sink_valueOptional
  | Loop_Sink_pure
  | Loop_Sink_map
  | Loop_Sink_map2
  | Loop_internal_fast
  | Loop_internal_start
  | Loop_internal_step
  | Loop_internal_function
  | Loop_internal_argument
  | MutablePrimitiveArray_Nats_Scope_new8
  | MutablePrimitiveArray_Nats_Scope_new16
  | MutablePrimitiveArray_Nats_Scope_new32
  | MutablePrimitiveArray_Ints_Scope_new8
  | MutablePrimitiveArray_Ints_Scope_new16
  | MutablePrimitiveArray_Ints_Scope_new32
  | MutablePrimitiveArray_Floats_Scope_new16
  | MutablePrimitiveArray_Floats_Scope_new32
  | MutablePrimitiveArray_elementBits
  | PrimitiveArray_elementBits
  | PrimitiveArray_withElementBits
  | PrimitiveArray_Nats_fromByteArray
  | PrimitiveArray_Ints_fromByteArray
  | PrimitiveArray_Floats_fromByteArray
  | PrimitiveArray_toByteArray
  | Loop_searchSorted
  | Float_round32
  | Float_round16
  | MutablePrimitiveArray_Nats_fromPinnedByteArray8
  | MutablePrimitiveArray_Nats_fromPinnedByteArray16
  | MutablePrimitiveArray_Nats_fromPinnedByteArray32
  | MutablePrimitiveArray_Nats_fromPinnedByteArray
  | MutablePrimitiveArray_Ints_fromRepresentation
  | MutablePrimitiveArray_Floats_fromRepresentation
  | MutablePrimitiveArray_contents
  | IO_mmap_read
  | IO_mmap_write
  | IO_mmap_create
  | PinnedByteArray_flush
  | PinnedByteArray_size
  | PinnedByteArray_fromForeignPtr
  | MutablePrimitiveArray_Floats_IO_new
  | MutablePrimitiveArray_Ints_IO_new
  | MutablePrimitiveArray_Nats_IO_new
  | MutablePrimitiveArray_Bits_IO_new
  | MutablePrimitiveArray_Nats_IO_new8
  | MutablePrimitiveArray_Nats_IO_new16
  | MutablePrimitiveArray_Nats_IO_new32
  | MutablePrimitiveArray_Ints_IO_new8
  | MutablePrimitiveArray_Ints_IO_new16
  | MutablePrimitiveArray_Ints_IO_new32
  | MutablePrimitiveArray_Floats_IO_new16
  | MutablePrimitiveArray_Floats_IO_new32
  | MutablePrimitiveArray_IO_thaw
  | MutablePrimitiveArray_IO_unsafeThaw
  | Loop_zipExactWith
  | Loop_flatten
  | Loop_parents
  | Loop_capture
  | Loop_internal_placeholder
  | Loop_internal_flatMap
  | Loop_readBoxed
  | Loop_fold
  deriving (Show, Eq, Ord, Enum, Bounded)

foreignFuncBuiltinName :: ForeignFunc -> Text
foreignFuncBuiltinName = \case
  IO_UDP_clientSocket_impl_v1 -> "IO.UDP.clientSocket.impl.v1"
  IO_UDP_UDPSocket_recv_impl_v1 -> "IO.UDP.UDPSocket.recv.impl.v1"
  IO_UDP_UDPSocket_send_impl_v1 -> "IO.UDP.UDPSocket.send.impl.v1"
  IO_UDP_UDPSocket_close_impl_v1 -> "IO.UDP.UDPSocket.close.impl.v1"
  IO_UDP_ListenSocket_close_impl_v1 -> "IO.UDP.ListenSocket.close.impl.v1"
  IO_UDP_UDPSocket_toText_impl_v1 -> "IO.UDP.UDPSocket.toText.impl.v1"
  IO_UDP_serverSocket_impl_v1 -> "IO.UDP.serverSocket.impl.v1"
  IO_UDP_ListenSocket_toText_impl_v1 -> "IO.UDP.ListenSocket.toText.impl.v1"
  IO_UDP_ListenSocket_recvFrom_impl_v1 -> "IO.UDP.ListenSocket.recvFrom.impl.v1"
  IO_UDP_ClientSockAddr_toText_v1 -> "IO.UDP.ClientSockAddr.toText.v1"
  IO_UDP_ListenSocket_sendTo_impl_v1 -> "IO.UDP.ListenSocket.sendTo.impl.v1"
  IO_openFile_impl_v3 -> "IO.openFile.impl.v3"
  IO_closeFile_impl_v3 -> "IO.closeFile.impl.v3"
  IO_isFileEOF_impl_v3 -> "IO.isFileEOF.impl.v3"
  IO_isFileOpen_impl_v3 -> "IO.isFileOpen.impl.v3"
  IO_getEcho_impl_v1 -> "IO.getEcho.impl.v1"
  IO_ready_impl_v1 -> "IO.ready.impl.v1"
  IO_getChar_impl_v1 -> "IO.getChar.impl.v1"
  IO_isSeekable_impl_v3 -> "IO.isSeekable.impl.v3"
  IO_seekHandle_impl_v3 -> "IO.seekHandle.impl.v3"
  IO_handlePosition_impl_v3 -> "IO.handlePosition.impl.v3"
  IO_getBuffering_impl_v3 -> "IO.getBuffering.impl.v3"
  IO_setBuffering_impl_v3 -> "IO.setBuffering.impl.v3"
  IO_setEcho_impl_v1 -> "IO.setEcho.impl.v1"
  IO_getLine_impl_v1 -> "IO.getLine.impl.v1"
  IO_getBytes_impl_v3 -> "IO.getBytes.impl.v3"
  IO_getSomeBytes_impl_v1 -> "IO.getSomeBytes.impl.v1"
  IO_putBytes_impl_v3 -> "IO.putBytes.impl.v3"
  IO_fillBuf_impl_v1 -> "IO.fillBuf.impl.v1"
  IO_putBuf_impl_v1 -> "IO.putBuf.impl.v1"
  IO_getBufSome_impl_v1 -> "IO.getBufSome.impl.v1"
  IO_systemTime_impl_v3 -> "IO.systemTime.impl.v3"
  IO_systemTimeMicroseconds_v1 -> "IO.systemTimeMicroseconds.v1"
  Clock_internals_monotonic_v1 -> "Clock.internals.monotonic.v1"
  Clock_internals_realtime_v1 -> "Clock.internals.realtime.v1"
  Clock_internals_processCPUTime_v1 -> "Clock.internals.processCPUTime.v1"
  Clock_internals_threadCPUTime_v1 -> "Clock.internals.threadCPUTime.v1"
  Clock_internals_sec_v1 -> "Clock.internals.sec.v1"
  Clock_internals_nsec_v1 -> "Clock.internals.nsec.v1"
  Clock_internals_systemTimeZone_v1 -> "Clock.internals.systemTimeZone.v1"
  IO_getTempDirectory_impl_v3 -> "IO.getTempDirectory.impl.v3"
  IO_createTempDirectory_impl_v3 -> "IO.createTempDirectory.impl.v3"
  IO_getCurrentDirectory_impl_v3 -> "IO.getCurrentDirectory.impl.v3"
  IO_setCurrentDirectory_impl_v3 -> "IO.setCurrentDirectory.impl.v3"
  IO_fileExists_impl_v3 -> "IO.fileExists.impl.v3"
  IO_getEnv_impl_v1 -> "IO.getEnv.impl.v1"
  IO_getArgs_impl_v1 -> "IO.getArgs.impl.v1"
  IO_isDirectory_impl_v3 -> "IO.isDirectory.impl.v3"
  IO_createDirectory_impl_v3 -> "IO.createDirectory.impl.v3"
  IO_removeDirectory_impl_v3 -> "IO.removeDirectory.impl.v3"
  IO_renameDirectory_impl_v3 -> "IO.renameDirectory.impl.v3"
  IO_directoryContents_impl_v3 -> "IO.directoryContents.impl.v3"
  IO_removeFile_impl_v3 -> "IO.removeFile.impl.v3"
  IO_renameFile_impl_v3 -> "IO.renameFile.impl.v3"
  IO_getFileTimestamp_impl_v3 -> "IO.getFileTimestamp.impl.v3"
  IO_getFilePermissions_impl_v1 -> "IO.getFilePermissions.impl.v1"
  IO_setFilePermissions_impl_v1 -> "IO.setFilePermissions.impl.v1"
  IO_getFileSize_impl_v3 -> "IO.getFileSize.impl.v3"
  IO_serverSocket_impl_v3 -> "IO.serverSocket.impl.v3"
  Socket_toText -> "Socket.toText"
  Handle_toText -> "Handle.toText"
  ThreadId_toText -> "ThreadId.toText"
  IO_socketPort_impl_v3 -> "IO.socketPort.impl.v3"
  IO_listen_impl_v3 -> "IO.listen.impl.v3"
  IO_clientSocket_impl_v3 -> "IO.clientSocket.impl.v3"
  IO_closeSocket_impl_v3 -> "IO.closeSocket.impl.v3"
  IO_socketAccept_impl_v3 -> "IO.socketAccept.impl.v3"
  IO_socketSend_impl_v3 -> "IO.socketSend.impl.v3"
  IO_socketReceive_impl_v3 -> "IO.socketReceive.impl.v3"
  IO_socketSendBuf_impl_v1 -> "IO.socketSendBuf.impl.v1"
  IO_socketReceiveBuf_impl_v1 -> "IO.socketReceiveBuf.impl.v1"
  IO_kill_impl_v3 -> "IO.kill.impl.v3"
  IO_delay_impl_v3 -> "IO.delay.impl.v3"
  IO_stdHandle -> "IO.stdHandle"
  IO_process_call -> "IO.process.call"
  IO_process_start -> "IO.process.start"
  IO_process_kill -> "IO.process.kill"
  IO_process_wait -> "IO.process.wait"
  IO_process_exitCode -> "IO.process.exitCode"
  MVar_new -> "MVar.new"
  MVar_newEmpty_v2 -> "MVar.newEmpty.v2"
  MVar_take_impl_v3 -> "MVar.take.impl.v3"
  MVar_tryTake -> "MVar.tryTake"
  MVar_put_impl_v3 -> "MVar.put.impl.v3"
  MVar_tryPut_impl_v3 -> "MVar.tryPut.impl.v3"
  MVar_swap_impl_v3 -> "MVar.swap.impl.v3"
  MVar_isEmpty -> "MVar.isEmpty"
  MVar_read_impl_v3 -> "MVar.read.impl.v3"
  MVar_tryRead_impl_v3 -> "MVar.tryRead.impl.v3"
  Char_toText -> "Char.toText"
  Text_repeat -> "Text.repeat"
  Text_reverse -> "Text.reverse"
  Text_toUppercase -> "Text.toUppercase"
  Text_toLowercase -> "Text.toLowercase"
  Text_toUtf8 -> "Text.toUtf8"
  Text_fromUtf8_impl_v3 -> "Text.fromUtf8.impl.v3"
  Tls_ClientConfig_default -> "Tls.ClientConfig.default"
  Tls_ServerConfig_default -> "Tls.ServerConfig.default"
  Tls_ClientConfig_certificates_set -> "Tls.ClientConfig.certificates.set"
  Tls_ServerConfig_certificates_set -> "Tls.ServerConfig.certificates.set"
  Tls_ClientConfig_certificates_get -> "Tls.ClientConfig.certificates.get"
  Tls_ClientConfig_alpn_set -> "Tls.ClientConfig.alpn.set"
  Tls_ServerConfig_alpn_set -> "Tls.ServerConfig.alpn.set"
  Tls_negotiatedProtocol -> "Tls.negotiatedProtocol"
  Tls_ServerConfig_certificates_get -> "Tls.ServerConfig.certificates.get"
  Tls_ClientConfig_validation_disableCertificateValidation -> "Tls.ClientConfig.validation.disableCertificateValidation"
  Tls_ClientConfig_validation_disableHostNameValidation -> "Tls.ClientConfig.validation.disableHostNameValidation"
  TVar_new -> "TVar.new"
  TVar_read -> "TVar.read"
  TVar_write -> "TVar.write"
  TVar_newIO -> "TVar.newIO"
  TVar_readIO -> "TVar.readIO"
  TVar_swap -> "TVar.swap"
  STM_retry -> "STM.retry"
  Promise_new -> "Promise.new"
  Promise_read -> "Promise.read"
  Promise_tryRead -> "Promise.tryRead"
  Promise_write -> "Promise.write"
  Tls_newClient_impl_v3 -> "Tls.newClient.impl.v3"
  Tls_newServer_impl_v3 -> "Tls.newServer.impl.v3"
  Tls_handshake_impl_v3 -> "Tls.handshake.impl.v3"
  Tls_send_impl_v3 -> "Tls.send.impl.v3"
  Tls_decodeCert_impl_v3 -> "Tls.decodeCert.impl.v3"
  Tls_encodeCert -> "Tls.encodeCert"
  Tls_decodePrivateKey -> "Tls.decodePrivateKey"
  Tls_encodePrivateKey -> "Tls.encodePrivateKey"
  Tls_receive_impl_v3 -> "Tls.receive.impl.v3"
  Tls_terminate_impl_v3 -> "Tls.terminate.impl.v3"
  Code_validateLinks -> "Code.validateLinks"
  Code_dependencies -> "Code.dependencies"
  Code_serialize -> "Code.serialize"
  Code_serialize_versioned -> "Code.serialize.versioned"
  Code_deserialize -> "Code.deserialize"
  Code_display -> "Code.display"
  Value_dependencies -> "Value.dependencies"
  Value_serialize -> "Value.serialize"
  Value_serialize_versioned -> "Value.serialize.versioned"
  Value_deserialize -> "Value.deserialize"
  Crypto_HashAlgorithm_Sha3_512 -> "crypto.HashAlgorithm.Sha3_512"
  Crypto_HashAlgorithm_Sha3_256 -> "crypto.HashAlgorithm.Sha3_256"
  Crypto_HashAlgorithm_Sha2_512 -> "crypto.HashAlgorithm.Sha2_512"
  Crypto_HashAlgorithm_Sha2_256 -> "crypto.HashAlgorithm.Sha2_256"
  Crypto_HashAlgorithm_Sha1 -> "crypto.HashAlgorithm.Sha1"
  Crypto_HashAlgorithm_Blake2b_512 -> "crypto.HashAlgorithm.Blake2b_512"
  Crypto_HashAlgorithm_Blake2b_256 -> "crypto.HashAlgorithm.Blake2b_256"
  Crypto_HashAlgorithm_Blake2s_256 -> "crypto.HashAlgorithm.Blake2s_256"
  Crypto_HashAlgorithm_Md5 -> "crypto.HashAlgorithm.Md5"
  Crypto_hashBytes -> "crypto.hashBytes"
  Crypto_hmacBytes -> "crypto.hmacBytes"
  Crypto_hash -> "crypto.hash"
  Crypto_hmac -> "crypto.hmac"
  Crypto_Argon2_HashRaw -> "crypto.argon2.hashRaw"
  Crypto_Argon2_VerifyRaw -> "crypto.argon2.verifyRaw"
  Crypto_P256_publicKey_impl -> "crypto.P256.publicKey.impl"
  Crypto_P256_signSha256_impl -> "crypto.P256.signSha256.impl"
  Crypto_P256_verifySha256_impl -> "crypto.P256.verifySha256.impl"
  Crypto_Ed25519_sign_impl -> "crypto.Ed25519.sign.impl"
  Crypto_Ed25519_verify_impl -> "crypto.Ed25519.verify.impl"
  Crypto_Rsa_sign_impl -> "crypto.Rsa.sign.impl"
  Crypto_Rsa_verify_impl -> "crypto.Rsa.verify.impl"
  Universal_murmurHash -> "Universal.murmurHash"
  IO_randomBytes -> "IO.randomBytes"
  Bytes_zlib_compress -> "Bytes.zlib.compress"
  Bytes_gzip_compress -> "Bytes.gzip.compress"
  Bytes_zstd_compress -> "Bytes.zstd.compress"
  Bytes_zlib_decompress -> "Bytes.zlib.decompress"
  Bytes_gzip_decompress -> "Bytes.gzip.decompress"
  Bytes_zstd_decompress -> "Bytes.zstd.decompress"
  Bytes_toBase16 -> "Bytes.toBase16"
  Bytes_toBase32 -> "Bytes.toBase32"
  Bytes_toBase64 -> "Bytes.toBase64"
  Bytes_toBase64UrlUnpadded -> "Bytes.toBase64UrlUnpadded"
  Bytes_fromBase16 -> "Bytes.fromBase16"
  Bytes_fromBase32 -> "Bytes.fromBase32"
  Bytes_fromBase64 -> "Bytes.fromBase64"
  Bytes_fromBase64UrlUnpadded -> "Bytes.fromBase64UrlUnpadded"
  Bytes_decodeNat64be -> "Bytes.decodeNat64be"
  Bytes_decodeNat64le -> "Bytes.decodeNat64le"
  Bytes_decodeNat32be -> "Bytes.decodeNat32be"
  Bytes_decodeNat32le -> "Bytes.decodeNat32le"
  Bytes_decodeNat16be -> "Bytes.decodeNat16be"
  Bytes_decodeNat16le -> "Bytes.decodeNat16le"
  Bytes_encodeNat64be -> "Bytes.encodeNat64be"
  Bytes_encodeNat64le -> "Bytes.encodeNat64le"
  Bytes_encodeNat32be -> "Bytes.encodeNat32be"
  Bytes_encodeNat32le -> "Bytes.encodeNat32le"
  Bytes_encodeNat16be -> "Bytes.encodeNat16be"
  Bytes_encodeNat16le -> "Bytes.encodeNat16le"
  MutableArray_copyTo_force -> "MutableArray.copyTo!"
  MutableByteArray_copyTo_force -> "MutableByteArray.copyTo!"
  ImmutableArray_copyTo_force -> "ImmutableArray.copyTo!"
  ImmutableArray_size -> "ImmutableArray.size"
  MutableArray_size -> "MutableArray.size"
  ImmutableByteArray_size -> "ImmutableByteArray.size"
  MutableByteArray_size -> "MutableByteArray.size"
  ImmutableByteArray_copyTo_force -> "ImmutableByteArray.copyTo!"
  MutableArray_read -> "MutableArray.read"
  MutableByteArray_read8 -> "MutableByteArray.read8"
  MutableByteArray_read16be -> "MutableByteArray.read16be"
  MutableByteArray_read24be -> "MutableByteArray.read24be"
  MutableByteArray_read32be -> "MutableByteArray.read32be"
  MutableByteArray_read40be -> "MutableByteArray.read40be"
  MutableByteArray_read64be -> "MutableByteArray.read64be"
  MutableByteArray_read16le -> "MutableByteArray.read16le"
  MutableByteArray_read24le -> "MutableByteArray.read24le"
  MutableByteArray_read32le -> "MutableByteArray.read32le"
  MutableByteArray_read40le -> "MutableByteArray.read40le"
  MutableByteArray_read64le -> "MutableByteArray.read64le"
  MutableArray_write -> "MutableArray.write"
  MutableByteArray_write8 -> "MutableByteArray.write8"
  MutableByteArray_write16be -> "MutableByteArray.write16be"
  MutableByteArray_write32be -> "MutableByteArray.write32be"
  MutableByteArray_write64be -> "MutableByteArray.write64be"
  MutableByteArray_write16le -> "MutableByteArray.write16le"
  MutableByteArray_write32le -> "MutableByteArray.write32le"
  MutableByteArray_write64le -> "MutableByteArray.write64le"
  ImmutableArray_read -> "ImmutableArray.read"
  ImmutableByteArray_read8 -> "ImmutableByteArray.read8"
  ImmutableByteArray_read16be -> "ImmutableByteArray.read16be"
  ImmutableByteArray_read24be -> "ImmutableByteArray.read24be"
  ImmutableByteArray_read32be -> "ImmutableByteArray.read32be"
  ImmutableByteArray_read40be -> "ImmutableByteArray.read40be"
  ImmutableByteArray_read64be -> "ImmutableByteArray.read64be"
  ImmutableByteArray_read16le -> "ImmutableByteArray.read16le"
  ImmutableByteArray_read24le -> "ImmutableByteArray.read24le"
  ImmutableByteArray_read32le -> "ImmutableByteArray.read32le"
  ImmutableByteArray_read40le -> "ImmutableByteArray.read40le"
  ImmutableByteArray_read64le -> "ImmutableByteArray.read64le"
  MutableByteArray_freeze_force -> "MutableByteArray.freeze!"
  MutableArray_freeze_force -> "MutableArray.freeze!"
  MutableByteArray_freeze -> "MutableByteArray.freeze"
  MutableArray_freeze -> "MutableArray.freeze"
  MutableByteArray_length -> "MutableByteArray.length"
  ImmutableByteArray_length -> "ImmutableByteArray.length"
  ImmutableByteArray_toBytes -> "ImmutableByteArray.toBytes"
  ImmutableByteArray_fromBytes -> "ImmutableByteArray.fromBytes"
  PinnedByteArray_cast -> "PinnedByteArray.cast"
  IO_array -> "IO.array"
  IO_arrayOf -> "IO.arrayOf"
  IO_bytearray -> "IO.bytearray"
  IO_bytearrayOf -> "IO.bytearrayOf"
  IO_pinnedByteArray -> "IO.pinnedByteArray"
  IO_pinnedByteArrayOf -> "IO.pinnedByteArrayOf"
  Scope_array -> "Scope.array"
  Scope_arrayOf -> "Scope.arrayOf"
  Scope_bytearray -> "Scope.bytearray"
  Scope_bytearrayOf -> "Scope.bytearrayOf"
  Scope_pinnedByteArray -> "Scope.pinnedByteArray"
  Scope_pinnedByteArrayOf -> "Scope.pinnedByteArrayOf"
  Text_patterns_literal -> "Text.patterns.literal"
  Text_patterns_digit -> "Text.patterns.digit"
  Text_patterns_letter -> "Text.patterns.letter"
  Text_patterns_space -> "Text.patterns.space"
  Text_patterns_punctuation -> "Text.patterns.punctuation"
  Text_patterns_anyChar -> "Text.patterns.anyChar"
  Text_patterns_eof -> "Text.patterns.eof"
  Text_patterns_charRange -> "Text.patterns.charRange"
  Text_patterns_notCharRange -> "Text.patterns.notCharRange"
  Text_patterns_charIn -> "Text.patterns.charIn"
  Text_patterns_notCharIn -> "Text.patterns.notCharIn"
  Pattern_many -> "Pattern.many"
  Pattern_many_corrected -> "Pattern.many.corrected"
  Pattern_capture -> "Pattern.capture"
  Pattern_captureAs -> "Pattern.captureAs"
  Pattern_join -> "Pattern.join"
  Pattern_or -> "Pattern.or"
  Pattern_lookahead -> "Pattern.lookahead"
  Pattern_negativeLookahead -> "Pattern.negativeLookahead"
  Pattern_replicate -> "Pattern.replicate"
  Pattern_run -> "Pattern.run"
  Pattern_isMatch -> "Pattern.isMatch"
  Char_Class_any -> "Char.Class.any"
  Char_Class_not -> "Char.Class.not"
  Char_Class_and -> "Char.Class.and"
  Char_Class_or -> "Char.Class.or"
  Char_Class_range -> "Char.Class.range"
  Char_Class_anyOf -> "Char.Class.anyOf"
  Char_Class_alphanumeric -> "Char.Class.alphanumeric"
  Char_Class_upper -> "Char.Class.upper"
  Char_Class_lower -> "Char.Class.lower"
  Char_Class_whitespace -> "Char.Class.whitespace"
  Char_Class_control -> "Char.Class.control"
  Char_Class_printable -> "Char.Class.printable"
  Char_Class_mark -> "Char.Class.mark"
  Char_Class_number -> "Char.Class.number"
  Char_Class_punctuation -> "Char.Class.punctuation"
  Char_Class_symbol -> "Char.Class.symbol"
  Char_Class_separator -> "Char.Class.separator"
  Char_Class_letter -> "Char.Class.letter"
  Char_Class_is -> "Char.Class.is"
  Text_patterns_char -> "Text.patterns.char"
  Text_patterns_lookbehind1 -> "Text.patterns.lookbehind"
  Text_patterns_negativeLookbehind1 -> "Text.patterns.negativeLookbehind"
  Map_tip -> "Map.Tip"
  Map_bin -> "Map.Bin"
  Map_insert -> "Map.insert"
  Map_lookup -> "Map.lookup"
  Map_fromList -> "Map.fromList"
  Map_eq -> "Map.=="
  Map_union -> "Map.union"
  Map_intersect -> "Map.intersect"
  Map_toList -> "Map.toList"
  List_range -> "List.range"
  List_sort -> "List.sort"
  Multimap_fromList -> "Multimap.fromList"
  Set_fromList -> "Set.fromList"
  Set_union -> "Set.union"
  Set_intersect -> "Set.intersect"
  Set_toList -> "Set.toList"
  Json_toText -> "Json.toText"
  Json_unconsText -> "Json.unconsText"
  Json_tryUnconsText -> "Json.tryUnconsText"
  Integer_toText -> "Integer.toText"
  Integer_fromText -> "Integer.fromText"
  Integer_unsafeFromText -> "Integer.unsafeFromText"
  Integer_fromInt -> "Integer.fromInt"
  Integer_toInt -> "Integer.toInt"
  Integer_add -> "Integer.add"
  Integer_sub -> "Integer.sub"
  Integer_mul -> "Integer.mul"
  Integer_div -> "Integer.div"
  Integer_mod -> "Integer.mod"
  Integer_pow -> "Integer.pow"
  Integer_shl -> "Integer.shiftLeft"
  Integer_shr -> "Integer.shiftRight"
  Integer_and -> "Integer.and"
  Integer_or -> "Integer.or"
  Integer_xor -> "Integer.xor"
  Integer_eq -> "Integer.eq"
  Integer_lt -> "Integer.lt"
  Integer_le -> "Integer.lteq"
  Integer_gt -> "Integer.gt"
  Integer_ge -> "Integer.gteq"
  Integer_neg -> "Integer.neg"
  Integer_abs -> "Integer.abs"
  Integer_signum -> "Integer.signum"
  Integer_toFloat -> "Integer.toFloat"
  Integer_popCount -> "Integer.popCount"
  Integer_truncate0 -> "Integer.truncate0"
  Integer_isEven -> "Integer.isEven"
  Integer_isOdd -> "Integer.isOdd"
  Natural_toText -> "Natural.toText"
  Natural_fromText -> "Natural.fromText"
  Natural_unsafeFromText -> "Natural.unsafeFromText"
  Natural_fromNat -> "Natural.fromNat"
  Natural_toNat -> "Natural.toNat"
  Natural_toFloat -> "Natural.toFloat"
  Natural_add -> "Natural.add"
  Natural_sub -> "Natural.sub"
  Natural_mul -> "Natural.mul"
  Natural_div -> "Natural.div"
  Natural_mod -> "Natural.mod"
  Natural_pow -> "Natural.pow"
  Natural_shl -> "Natural.shiftLeft"
  Natural_shr -> "Natural.shiftRight"
  Natural_and -> "Natural.and"
  Natural_or -> "Natural.or"
  Natural_xor -> "Natural.xor"
  Natural_eq -> "Natural.eq"
  Natural_lt -> "Natural.lt"
  Natural_le -> "Natural.lteq"
  Natural_gt -> "Natural.gt"
  Natural_ge -> "Natural.gteq"
  Natural_popCount -> "Natural.popCount"
  Natural_isEven -> "Natural.isEven"
  Natural_isOdd -> "Natural.isOdd"
  Universal_murmurHashUntyped -> "Universal.murmurHashUntyped"
  FFI_openDLL -> "FFI.openDLL"
  FFI_int64 -> "FFI.int64"
  FFI_int32 -> "FFI.int32"
  FFI_int16 -> "FFI.int16"
  FFI_int8 -> "FFI.int8"
  FFI_uint64 -> "FFI.uint64"
  FFI_uint32 -> "FFI.uint32"
  FFI_uint16 -> "FFI.uint16"
  FFI_uint8 -> "FFI.uint8"
  FFI_double -> "FFI.double"
  FFI_float -> "FFI.float"
  FFI_void -> "FFI.void"
  FFI_pinnedByteArray -> "FFI.pinnedByteArray"
  FFI_ptr -> "FFI.ptr"
  FFI_base -> "FFI.base"
  FFI_baseIO -> "FFI.baseIO"
  FFI_arr -> "FFI.arr"
  FFI_Spec_variadic -> "FFI.Spec.variadic"
  FFI_funcType -> "FFI.functionPtr"
  FFI_freeCallback -> "FFI.freeCallback"
  MutablePrimitiveArray_Floats_Scope_new -> "MutablePrimitiveArray.Floats.Scope.new"
  MutablePrimitiveArray_Ints_Scope_new -> "MutablePrimitiveArray.Ints.Scope.new"
  MutablePrimitiveArray_Nats_Scope_new -> "MutablePrimitiveArray.Nats.Scope.new"
  MutablePrimitiveArray_Bits_Scope_new -> "MutablePrimitiveArray.Bits.Scope.new"
  MutablePrimitiveArray_size -> "MutablePrimitiveArray.size"
  MutablePrimitiveArray_read -> "MutablePrimitiveArray.read"
  MutablePrimitiveArray_write -> "MutablePrimitiveArray.write"
  MutablePrimitiveArray_copyTo -> "MutablePrimitiveArray.copyTo"
  MutablePrimitiveArray_fill -> "MutablePrimitiveArray.fill"
  MutablePrimitiveArray_freeze -> "MutablePrimitiveArray.freeze"
  MutablePrimitiveArray_Scope_thaw -> "MutablePrimitiveArray.Scope.thaw"
  MutablePrimitiveArray_unsafeFreeze -> "MutablePrimitiveArray.unsafeFreeze"
  MutablePrimitiveArray_Scope_unsafeThaw -> "MutablePrimitiveArray.Scope.unsafeThaw"
  MutablePrimitiveArray_Bits_count -> "MutablePrimitiveArray.Bits.count"
  Float_mulAdd -> "Float.mulAdd"
  PrimitiveArray_Floats_fromList -> "PrimitiveArray.Floats.fromList"
  PrimitiveArray_Ints_fromList -> "PrimitiveArray.Ints.fromList"
  PrimitiveArray_Nats_fromList -> "PrimitiveArray.Nats.fromList"
  PrimitiveArray_Bits_fromList -> "PrimitiveArray.Bits.fromList"
  PrimitiveArray_toList -> "PrimitiveArray.toList"
  PrimitiveArray_size -> "PrimitiveArray.size"
  PrimitiveArray_Floats_toRepresentation -> "PrimitiveArray.Floats.toRepresentation"
  PrimitiveArray_Floats_fromRepresentation -> "PrimitiveArray.Floats.fromRepresentation"
  PrimitiveArray_Ints_toRepresentation -> "PrimitiveArray.Ints.toRepresentation"
  PrimitiveArray_Ints_fromRepresentation -> "PrimitiveArray.Ints.fromRepresentation"
  PrimitiveArray_Nats_fromBytes64be -> "PrimitiveArray.Nats.fromBytes64be"
  PrimitiveArray_Nats_fromBytes64le -> "PrimitiveArray.Nats.fromBytes64le"
  Bytes_fromNats64be -> "Bytes.fromNats64be"
  Bytes_fromNats64le -> "Bytes.fromNats64le"
  PrimitiveArray_read -> "PrimitiveArray.read"
  MutablePrimitiveArray_internal_read -> "MutablePrimitiveArray.internal.read"
  MutablePrimitiveArray_internal_write -> "MutablePrimitiveArray.internal.write"
  MutablePrimitiveArray_internal_newLike -> "MutablePrimitiveArray.internal.newLike"
  MutablePrimitiveArray_compress -> "MutablePrimitiveArray.compress"
  MutablePrimitiveArray_gather -> "MutablePrimitiveArray.gather"
  MutablePrimitiveArray_gatherOr -> "MutablePrimitiveArray.gatherOr"
  MutablePrimitiveArray_Bits_indices -> "MutablePrimitiveArray.Bits.indices"
  MutablePrimitiveArray_Nats_range -> "MutablePrimitiveArray.Nats.range"
  MutablePrimitiveArray_Floats_sort -> "MutablePrimitiveArray.Floats.sort"
  MutablePrimitiveArray_Floats_matrixMultiply -> "MutablePrimitiveArray.Floats.matrixMultiply"
  MutablePrimitiveArray_Floats_sort_descending -> "MutablePrimitiveArray.Floats.sort.descending"
  MutablePrimitiveArray_Floats_sort_indices -> "MutablePrimitiveArray.Floats.sort.indices"
  MutablePrimitiveArray_Floats_sort_descending_indices -> "MutablePrimitiveArray.Floats.sort.descending.indices"
  MutablePrimitiveArray_Floats_min_index -> "MutablePrimitiveArray.Floats.min.index"
  MutablePrimitiveArray_Floats_max_index -> "MutablePrimitiveArray.Floats.max.index"
  MutablePrimitiveArray_Floats_search_indices -> "MutablePrimitiveArray.Floats.search.indices"
  MutablePrimitiveArray_Floats_smallest_indices -> "MutablePrimitiveArray.Floats.smallest.indices"
  MutablePrimitiveArray_Floats_largest_indices -> "MutablePrimitiveArray.Floats.largest.indices"
  MutablePrimitiveArray_Ints_sort -> "MutablePrimitiveArray.Ints.sort"
  MutablePrimitiveArray_Ints_sort_descending -> "MutablePrimitiveArray.Ints.sort.descending"
  MutablePrimitiveArray_Ints_sort_indices -> "MutablePrimitiveArray.Ints.sort.indices"
  MutablePrimitiveArray_Ints_sort_descending_indices -> "MutablePrimitiveArray.Ints.sort.descending.indices"
  MutablePrimitiveArray_Ints_min_index -> "MutablePrimitiveArray.Ints.min.index"
  MutablePrimitiveArray_Ints_max_index -> "MutablePrimitiveArray.Ints.max.index"
  MutablePrimitiveArray_Ints_search_indices -> "MutablePrimitiveArray.Ints.search.indices"
  MutablePrimitiveArray_Ints_smallest_indices -> "MutablePrimitiveArray.Ints.smallest.indices"
  MutablePrimitiveArray_Ints_largest_indices -> "MutablePrimitiveArray.Ints.largest.indices"
  MutablePrimitiveArray_Nats_sort -> "MutablePrimitiveArray.Nats.sort"
  MutablePrimitiveArray_Nats_sort_descending -> "MutablePrimitiveArray.Nats.sort.descending"
  MutablePrimitiveArray_Nats_sort_indices -> "MutablePrimitiveArray.Nats.sort.indices"
  MutablePrimitiveArray_Nats_sort_descending_indices -> "MutablePrimitiveArray.Nats.sort.descending.indices"
  MutablePrimitiveArray_Nats_min_index -> "MutablePrimitiveArray.Nats.min.index"
  MutablePrimitiveArray_Nats_max_index -> "MutablePrimitiveArray.Nats.max.index"
  MutablePrimitiveArray_Nats_search_indices -> "MutablePrimitiveArray.Nats.search.indices"
  MutablePrimitiveArray_Nats_smallest_indices -> "MutablePrimitiveArray.Nats.smallest.indices"
  MutablePrimitiveArray_Nats_largest_indices -> "MutablePrimitiveArray.Nats.largest.indices"
  MutablePrimitiveArray_Bits_sort -> "MutablePrimitiveArray.Bits.sort"
  MutablePrimitiveArray_Bits_sort_descending -> "MutablePrimitiveArray.Bits.sort.descending"
  MutablePrimitiveArray_Bits_sort_indices -> "MutablePrimitiveArray.Bits.sort.indices"
  MutablePrimitiveArray_Bits_sort_descending_indices -> "MutablePrimitiveArray.Bits.sort.descending.indices"
  MutablePrimitiveArray_Bits_min_index -> "MutablePrimitiveArray.Bits.min.index"
  MutablePrimitiveArray_Bits_max_index -> "MutablePrimitiveArray.Bits.max.index"
  MutablePrimitiveArray_Bits_search_indices -> "MutablePrimitiveArray.Bits.search.indices"
  MutablePrimitiveArray_Bits_smallest_indices -> "MutablePrimitiveArray.Bits.smallest.indices"
  MutablePrimitiveArray_Bits_largest_indices -> "MutablePrimitiveArray.Bits.largest.indices"
  Loop_scalar -> "Loop.scalar"
  Loop_expand -> "Loop.expand"
  Loop_index -> "Loop.index"
  Loop_read -> "Loop.read"
  Loop_map -> "Loop.map"
  Loop_zipWith -> "Loop.zipWith"
  Loop_alignWith -> "Loop.alignWith"
  Loop_somes -> "Loop.somes"
  Loop_filter -> "Loop.filter"
  Loop_takeThrough -> "Loop.takeThrough"
  Loop_nats -> "Loop.nats"
  Loop_scan -> "Loop.scan"
  Loop_scanLeft -> "Loop.scanLeft"
  Loop_broadcast -> "Loop.broadcast"
  Loop_spread -> "Loop.spread"
  Loop_reduce -> "Loop.reduce"
  Loop_foldLeft -> "Loop.foldLeft"
  Loop_collectBoxed -> "Loop.collectBoxed"
  Loop_Sink_into -> "Loop.Sink.into"
  Loop_Sink_scatterWith -> "Loop.Sink.scatterWith"
  Loop_Sink_collect -> "Loop.Sink.collect"
  Loop_Sink_valueOptional -> "Loop.Sink.valueOptional"
  Loop_Sink_pure -> "Loop.Sink.pure"
  Loop_Sink_map -> "Loop.Sink.map"
  Loop_Sink_map2 -> "Loop.Sink.map2"
  Loop_internal_fast -> "Loop.internal.fast"
  Loop_internal_start -> "Loop.internal.start"
  Loop_internal_step -> "Loop.internal.step"
  Loop_internal_function -> "Loop.internal.function"
  Loop_internal_argument -> "Loop.internal.argument"
  FFI_getDLLSym -> "FFI.getDLLSym"
  FFI_getDLLSymPtr -> "FFI.getDLLSymPtr"
  Bytes_read -> "Bytes.read"
  Bytes_read16be -> "Bytes.read16be"
  Bytes_read16le -> "Bytes.read16le"
  Bytes_read32be -> "Bytes.read32be"
  Bytes_read32le -> "Bytes.read32le"
  Bytes_read64be -> "Bytes.read64be"
  Bytes_read64le -> "Bytes.read64le"
  FFI_Ptr_Int8_allocate -> "FFI.Ptr.Int8.allocate"
  FFI_Ptr_Int16_allocate -> "FFI.Ptr.Int16.allocate"
  FFI_Ptr_Int32_allocate -> "FFI.Ptr.Int32.allocate"
  FFI_Ptr_Int_allocate -> "FFI.Ptr.Int.allocate"
  FFI_Ptr_Nat8_allocate -> "FFI.Ptr.Nat8.allocate"
  FFI_Ptr_Nat16_allocate -> "FFI.Ptr.Nat16.allocate"
  FFI_Ptr_Nat32_allocate -> "FFI.Ptr.Nat32.allocate"
  FFI_Ptr_Nat_allocate -> "FFI.Ptr.Nat.allocate"
  FFI_Ptr_Float32_allocate -> "FFI.Ptr.Float32.allocate"
  FFI_Ptr_Float_allocate -> "FFI.Ptr.Float.allocate"
  FFI_Ptr_Int8_get -> "FFI.Ptr.Int8.get"
  FFI_Ptr_Int16_get -> "FFI.Ptr.Int16.get"
  FFI_Ptr_Int32_get -> "FFI.Ptr.Int32.get"
  FFI_Ptr_Int_get -> "FFI.Ptr.Int.get"
  FFI_Ptr_Nat8_get -> "FFI.Ptr.Nat8.get"
  FFI_Ptr_Nat16_get -> "FFI.Ptr.Nat16.get"
  FFI_Ptr_Nat32_get -> "FFI.Ptr.Nat32.get"
  FFI_Ptr_Nat_get -> "FFI.Ptr.Nat.get"
  FFI_Ptr_Float32_get -> "FFI.Ptr.Float32.get"
  FFI_Ptr_Float_get -> "FFI.Ptr.Float.get"
  FFI_Ptr_Int8_getAt -> "FFI.Ptr.Int8.getAt"
  FFI_Ptr_Int16_getAt -> "FFI.Ptr.Int16.getAt"
  FFI_Ptr_Int32_getAt -> "FFI.Ptr.Int32.getAt"
  FFI_Ptr_Int_getAt -> "FFI.Ptr.Int.getAt"
  FFI_Ptr_Nat8_getAt -> "FFI.Ptr.Nat8.getAt"
  FFI_Ptr_Nat16_getAt -> "FFI.Ptr.Nat16.getAt"
  FFI_Ptr_Nat32_getAt -> "FFI.Ptr.Nat32.getAt"
  FFI_Ptr_Nat_getAt -> "FFI.Ptr.Nat.getAt"
  FFI_Ptr_Float32_getAt -> "FFI.Ptr.Float32.getAt"
  FFI_Ptr_Float_getAt -> "FFI.Ptr.Float.getAt"
  FFI_Ptr_Int8_set -> "FFI.Ptr.Int8.set"
  FFI_Ptr_Int16_set -> "FFI.Ptr.Int16.set"
  FFI_Ptr_Int32_set -> "FFI.Ptr.Int32.set"
  FFI_Ptr_Int_set -> "FFI.Ptr.Int.set"
  FFI_Ptr_Nat8_set -> "FFI.Ptr.Nat8.set"
  FFI_Ptr_Nat16_set -> "FFI.Ptr.Nat16.set"
  FFI_Ptr_Nat32_set -> "FFI.Ptr.Nat32.set"
  FFI_Ptr_Nat_set -> "FFI.Ptr.Nat.set"
  FFI_Ptr_Float32_set -> "FFI.Ptr.Float32.set"
  FFI_Ptr_Float_set -> "FFI.Ptr.Float.set"
  FFI_Ptr_Int8_setAt -> "FFI.Ptr.Int8.setAt"
  FFI_Ptr_Int16_setAt -> "FFI.Ptr.Int16.setAt"
  FFI_Ptr_Int32_setAt -> "FFI.Ptr.Int32.setAt"
  FFI_Ptr_Int_setAt -> "FFI.Ptr.Int.setAt"
  FFI_Ptr_Nat8_setAt -> "FFI.Ptr.Nat8.setAt"
  FFI_Ptr_Nat16_setAt -> "FFI.Ptr.Nat16.setAt"
  FFI_Ptr_Nat32_setAt -> "FFI.Ptr.Nat32.setAt"
  FFI_Ptr_Nat_setAt -> "FFI.Ptr.Nat.setAt"
  FFI_Ptr_Float32_setAt -> "FFI.Ptr.Float32.setAt"
  FFI_Ptr_Float_setAt -> "FFI.Ptr.Float.setAt"
  FFI_Ptr_Ptr_allocate -> "FFI.Ptr.Ptr.allocate"
  FFI_Ptr_Ptr_get -> "FFI.Ptr.Ptr.get"
  FFI_Ptr_Ptr_set -> "FFI.Ptr.Ptr.set"
  FFI_Ptr_Ptr_getAt -> "FFI.Ptr.Ptr.getAt"
  FFI_Ptr_Ptr_setAt -> "FFI.Ptr.Ptr.setAt"
  FFI_Ptr_free -> "FFI.Ptr.free"
  PinnedByteArray_contents -> "PinnedByteArray.contents"
  FFI_Ptr_null -> "FFI.Ptr.null"
  FFI_ForeignPtr_new_foreign -> "FFI.ForeignPtr.new.foreign"
  FFI_ForeignPtr_addCFinalizer -> "FFI.ForeignPtr.addCFinalizer"
  FFI_ForeignPtr_unsafeContents -> "FFI.ForeignPtr.unsafeContents"
  FFI_ForeignPtr_Int8_allocate -> "FFI.ForeignPtr.Int8.allocate"
  FFI_ForeignPtr_Int16_allocate -> "FFI.ForeignPtr.Int16.allocate"
  FFI_ForeignPtr_Int32_allocate -> "FFI.ForeignPtr.Int32.allocate"
  FFI_ForeignPtr_Int_allocate -> "FFI.ForeignPtr.Int.allocate"
  FFI_ForeignPtr_Nat8_allocate -> "FFI.ForeignPtr.Nat8.allocate"
  FFI_ForeignPtr_Nat16_allocate -> "FFI.ForeignPtr.Nat16.allocate"
  FFI_ForeignPtr_Nat32_allocate -> "FFI.ForeignPtr.Nat32.allocate"
  FFI_ForeignPtr_Nat_allocate -> "FFI.ForeignPtr.Nat.allocate"
  FFI_ForeignPtr_Float32_allocate -> "FFI.ForeignPtr.Float32.allocate"
  FFI_ForeignPtr_Float_allocate -> "FFI.ForeignPtr.Float.allocate"
  FFI_ForeignPtr_Ptr_allocate -> "FFI.ForeignPtr.Ptr.allocate"
  IO_signal_available -> "IO.signal.available"
  IO_signal_subscribe -> "IO.signal.subscribe"
  IO_signal_Subscription_await -> "IO.signal.Subscription.await"
  IO_signal_Subscription_close -> "IO.signal.Subscription.close"
  MutablePrimitiveArray_Nats_Scope_new8 -> "MutablePrimitiveArray.Nats.Scope.new8"
  MutablePrimitiveArray_Nats_Scope_new16 -> "MutablePrimitiveArray.Nats.Scope.new16"
  MutablePrimitiveArray_Nats_Scope_new32 -> "MutablePrimitiveArray.Nats.Scope.new32"
  MutablePrimitiveArray_Ints_Scope_new8 -> "MutablePrimitiveArray.Ints.Scope.new8"
  MutablePrimitiveArray_Ints_Scope_new16 -> "MutablePrimitiveArray.Ints.Scope.new16"
  MutablePrimitiveArray_Ints_Scope_new32 -> "MutablePrimitiveArray.Ints.Scope.new32"
  MutablePrimitiveArray_Floats_Scope_new16 -> "MutablePrimitiveArray.Floats.Scope.new16"
  MutablePrimitiveArray_Floats_Scope_new32 -> "MutablePrimitiveArray.Floats.Scope.new32"
  MutablePrimitiveArray_elementBits -> "MutablePrimitiveArray.elementBits"
  PrimitiveArray_elementBits -> "PrimitiveArray.elementBits"
  PrimitiveArray_withElementBits -> "PrimitiveArray.withElementBits"
  PrimitiveArray_Nats_fromByteArray -> "PrimitiveArray.Nats.fromByteArray"
  PrimitiveArray_Ints_fromByteArray -> "PrimitiveArray.Ints.fromByteArray"
  PrimitiveArray_Floats_fromByteArray -> "PrimitiveArray.Floats.fromByteArray"
  PrimitiveArray_toByteArray -> "PrimitiveArray.toByteArray"
  Loop_searchSorted -> "Loop.searchSorted"
  Float_round32 -> "Float.round32"
  Float_round16 -> "Float.round16"
  MutablePrimitiveArray_Nats_fromPinnedByteArray8 -> "MutablePrimitiveArray.Nats.fromPinnedByteArray8"
  MutablePrimitiveArray_Nats_fromPinnedByteArray16 -> "MutablePrimitiveArray.Nats.fromPinnedByteArray16"
  MutablePrimitiveArray_Nats_fromPinnedByteArray32 -> "MutablePrimitiveArray.Nats.fromPinnedByteArray32"
  MutablePrimitiveArray_Nats_fromPinnedByteArray -> "MutablePrimitiveArray.Nats.fromPinnedByteArray"
  MutablePrimitiveArray_Ints_fromRepresentation -> "MutablePrimitiveArray.Ints.fromRepresentation"
  MutablePrimitiveArray_Floats_fromRepresentation -> "MutablePrimitiveArray.Floats.fromRepresentation"
  MutablePrimitiveArray_contents -> "MutablePrimitiveArray.contents"
  IO_mmap_read -> "IO.mmap.read"
  IO_mmap_write -> "IO.mmap.write"
  IO_mmap_create -> "IO.mmap.create"
  PinnedByteArray_flush -> "PinnedByteArray.flush"
  PinnedByteArray_size -> "PinnedByteArray.size"
  PinnedByteArray_fromForeignPtr -> "PinnedByteArray.fromForeignPtr"
  MutablePrimitiveArray_Floats_IO_new -> "MutablePrimitiveArray.Floats.IO.new"
  MutablePrimitiveArray_Ints_IO_new -> "MutablePrimitiveArray.Ints.IO.new"
  MutablePrimitiveArray_Nats_IO_new -> "MutablePrimitiveArray.Nats.IO.new"
  MutablePrimitiveArray_Bits_IO_new -> "MutablePrimitiveArray.Bits.IO.new"
  MutablePrimitiveArray_Nats_IO_new8 -> "MutablePrimitiveArray.Nats.IO.new8"
  MutablePrimitiveArray_Nats_IO_new16 -> "MutablePrimitiveArray.Nats.IO.new16"
  MutablePrimitiveArray_Nats_IO_new32 -> "MutablePrimitiveArray.Nats.IO.new32"
  MutablePrimitiveArray_Ints_IO_new8 -> "MutablePrimitiveArray.Ints.IO.new8"
  MutablePrimitiveArray_Ints_IO_new16 -> "MutablePrimitiveArray.Ints.IO.new16"
  MutablePrimitiveArray_Ints_IO_new32 -> "MutablePrimitiveArray.Ints.IO.new32"
  MutablePrimitiveArray_Floats_IO_new16 -> "MutablePrimitiveArray.Floats.IO.new16"
  MutablePrimitiveArray_Floats_IO_new32 -> "MutablePrimitiveArray.Floats.IO.new32"
  MutablePrimitiveArray_IO_thaw -> "MutablePrimitiveArray.IO.thaw"
  MutablePrimitiveArray_IO_unsafeThaw -> "MutablePrimitiveArray.IO.unsafeThaw"
  Loop_zipExactWith -> "Loop.zipExactWith"
  Loop_flatten -> "Loop.flatten"
  Loop_parents -> "Loop.parents"
  Loop_capture -> "Loop.capture"
  Loop_internal_placeholder -> "Loop.internal.placeholder"
  Loop_internal_flatMap -> "Loop.internal.flatMap"
  Loop_readBoxed -> "Loop.readBoxed"
  Loop_fold -> "Loop.fold"

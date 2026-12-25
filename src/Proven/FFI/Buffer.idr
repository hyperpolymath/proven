-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
||| C FFI exports for SafeBuffer
module Proven.FFI.Buffer

import Proven.SafeBuffer
import Proven.Core

%default total

--------------------------------------------------------------------------------
-- FFI Type Wrappers
--------------------------------------------------------------------------------

public export
ByteBuffer : Type
ByteBuffer = DynBuffer Bits8

--------------------------------------------------------------------------------
-- FFI Functions
--------------------------------------------------------------------------------

export
ffi_buffer_new : Bits64 -> PrimIO ByteBuffer
ffi_buffer_new capacity = toPrim (pure (emptyDyn (cast capacity)))

export
ffi_buffer_write : ByteBuffer -> List Bits8 -> PrimIO (Maybe ByteBuffer)
ffi_buffer_write buf bytes = toPrim (pure (writeMany bytes buf))

export
ffi_buffer_capacity : ByteBuffer -> PrimIO Bits64
ffi_buffer_capacity buf = toPrim (pure (cast buf.capacity))

export
ffi_buffer_size : ByteBuffer -> PrimIO Bits64
ffi_buffer_size buf = toPrim (pure (cast (dynLength buf)))

export
ffi_buffer_is_full : ByteBuffer -> PrimIO Bool
ffi_buffer_is_full buf = toPrim (pure (isFull buf))

export
ffi_buffer_remaining : ByteBuffer -> PrimIO Bits64
ffi_buffer_remaining buf = toPrim (pure (cast (remaining buf)))

export
ffi_buffer_free : ByteBuffer -> PrimIO ()
ffi_buffer_free buf = toPrim (pure ())

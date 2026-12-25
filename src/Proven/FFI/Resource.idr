-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
||| C FFI exports for SafeResource
module Proven.FFI.Resource

import Proven.SafeResource
import Proven.Core

%default total

--------------------------------------------------------------------------------
-- FFI Type Wrappers
--------------------------------------------------------------------------------

public export
U64ResourceHandle : Type
U64ResourceHandle = ResourceHandle Bits64

--------------------------------------------------------------------------------
-- FFI Functions
--------------------------------------------------------------------------------

export
ffi_resource_new_handle : Bits64 -> PrimIO U64ResourceHandle
ffi_resource_new_handle id = toPrim (pure (newHandle id))

export
ffi_resource_mark_acquired : U64ResourceHandle -> Bits64 -> PrimIO U64ResourceHandle
ffi_resource_mark_acquired handle timestamp = toPrim (pure (markAcquired (cast timestamp) handle))

export
ffi_resource_mark_released : U64ResourceHandle -> Bits64 -> PrimIO U64ResourceHandle
ffi_resource_mark_released handle timestamp = toPrim (pure (markReleased (cast timestamp) handle))

export
ffi_resource_is_held : U64ResourceHandle -> PrimIO Bool
ffi_resource_is_held handle = toPrim (pure (isHeld handle))

export
ffi_resource_get_state : U64ResourceHandle -> PrimIO Bits32
ffi_resource_get_state handle = toPrim $ pure $ case handle.state of
  Unacquired => 0
  Acquired => 1
  Released => 2

export
ffi_resource_free_handle : U64ResourceHandle -> PrimIO ()
ffi_resource_free_handle handle = toPrim (pure ())

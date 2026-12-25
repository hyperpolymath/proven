-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
||| C FFI exports for SafeLRU
|||
||| This module provides C-compatible FFI exports for the SafeLRU module
||| to be called from Zig/Rust/C/Ephapax
module Proven.FFI.LRU

import Proven.SafeLRU
import Proven.Core
import Data.String

%default total

--------------------------------------------------------------------------------
-- FFI Type Wrappers
--------------------------------------------------------------------------------

-- For FFI, we use String keys and List Bits8 (byte arrays) as values
-- This maps to C char* and byte arrays

public export
ByteLRUCache : Type
ByteLRUCache = LRUCache String (List Bits8)

--------------------------------------------------------------------------------
-- FFI Functions (exported to C)
--------------------------------------------------------------------------------

||| Create a new LRU cache with given capacity
export
ffi_lru_new : Bits64 -> PrimIO ByteLRUCache
ffi_lru_new capacity = toPrim (pure (empty (cast capacity)))

||| Put a key-value pair into the cache
||| Returns updated cache
export
ffi_lru_put : ByteLRUCache -> String -> List Bits8 -> PrimIO ByteLRUCache
ffi_lru_put cache key value = toPrim (pure (put key value cache))

||| Get a value from the cache
||| Returns (has_value, value_ptr, value_len, updated_cache)
export
ffi_lru_get : ByteLRUCache -> String -> PrimIO (Maybe (List Bits8), ByteLRUCache)
ffi_lru_get cache key =
  toPrim $ pure $ case get key cache of
    Nothing => (Nothing, cache)
    Just (val, newCache) => (Just val, newCache)

||| Check if cache contains a key
export
ffi_lru_contains : ByteLRUCache -> String -> PrimIO Bool
ffi_lru_contains cache key = toPrim (pure (Proven.SafeLRU.isInfixOf key cache))

||| Get current cache size
export
ffi_lru_size : ByteLRUCache -> PrimIO Bits64
ffi_lru_size cache = toPrim (pure (cast (size cache)))

||| Check if cache is full
export
ffi_lru_is_full : ByteLRUCache -> PrimIO Bool
ffi_lru_is_full cache = toPrim (pure (isFull cache))

||| Free the cache (no-op in Idris2 with GC, but needed for FFI)
export
ffi_lru_free : ByteLRUCache -> PrimIO ()
ffi_lru_free cache = toPrim (pure ())

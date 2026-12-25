-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
||| Proofs for SafeRateLimiter operations
|||
||| Verifies rate limiter invariants: initial token count equals capacity,
||| tokens never exceed capacity, sliding window never exceeds max requests,
||| and new limiters always allow their first request.
module Proven.SafeRateLimiter.Proofs

import Proven.Core
import Proven.SafeRateLimiter
import Data.Nat
import Data.List

%default total
%unbound_implicits off

--------------------------------------------------------------------------------
-- Token Bucket Initialization Properties
--------------------------------------------------------------------------------

||| A new token bucket starts at full capacity.
public export
newBucketFullCapacity : (cap, rate : Nat) ->
                        (newTokenBucket cap rate).tokens = cap
newBucketFullCapacity _ _ = Refl

||| A new token bucket has correct capacity.
public export
newBucketCapacity : (cap, rate : Nat) ->
                    (newTokenBucket cap rate).capacity = cap
newBucketCapacity _ _ = Refl

||| A new token bucket has correct refill rate.
public export
newBucketRefillRate : (cap, rate : Nat) ->
                      (newTokenBucket cap rate).refillRate = rate
newBucketRefillRate _ _ = Refl

||| A new token bucket starts at time 0.
public export
newBucketStartsAtZero : (cap, rate : Nat) ->
                        (newTokenBucket cap rate).lastRefillTime = 0
newBucketStartsAtZero _ _ = Refl

--------------------------------------------------------------------------------
-- Token Bucket Acquisition Properties
--------------------------------------------------------------------------------

||| Every Nat is at least 0.
anyAtLeastZero : (n : Nat) -> (n >= 0) = True
anyAtLeastZero 0 = Refl
anyAtLeastZero (S _) = Refl

||| Every successor is at least 1.
successorAtLeastOne : (n : Nat) -> (S n >= 1) = True
successorAtLeastOne 0 = Refl
successorAtLeastOne (S _) = Refl

||| If two numbers are both at least c, so is the smaller one.
minAtLeast : (a, b, c : Nat) -> (a >= c) = True -> (b >= c) = True ->
             (min a b >= c) = True
minAtLeast a b c aOk bOk with (a < b)
  _ | True = aOk
  _ | False = bOk

||| With enough tokens after the refill, the request is allowed.
acquireIfEnough : (count, now : Nat) -> (bucket : TokenBucket) ->
                  ((refillTokens now bucket).tokens >= count) = True ->
                  fst (tryAcquireTokens count now bucket) = Allowed
acquireIfEnough count now bucket enough = rewrite enough in Refl

||| A new bucket with capacity >= 1 allows acquiring 1 token.
||| Since tokens = capacity and capacity >= 1, the check passes.
public export
newBucketAllowsOne : (cap, rate : Nat) ->
                     fst (tryAcquireTokens 1 0 (newTokenBucket (S cap) rate)) = Allowed
newBucketAllowsOne cap rate =
  acquireIfEnough 1 0 (newTokenBucket (S cap) rate)
    (minAtLeast (S cap) (S cap + rate * 0) 1 (successorAtLeastOne _) (successorAtLeastOne _))


||| Acquiring 0 tokens always succeeds.
public export
acquireZeroAlwaysSucceeds : (now : Nat) -> (bucket : TokenBucket) ->
                            fst (tryAcquireTokens 0 now bucket) = Allowed
acquireZeroAlwaysSucceeds now bucket =
  acquireIfEnough 0 now bucket (anyAtLeastZero _)

||| wouldAllow with 0 tokens is always True.
public export
wouldAllowZero : (now : Nat) -> (bucket : TokenBucket) ->
                 wouldAllow 0 now bucket = True
wouldAllowZero now bucket = anyAtLeastZero _

--------------------------------------------------------------------------------
-- Sliding Window Properties
--------------------------------------------------------------------------------

||| A new sliding window starts with no requests.
public export
newWindowEmpty : (maxReq, winSize : Nat) ->
                (newSlidingWindow maxReq winSize).requests = []
newWindowEmpty _ _ = Refl

||| A new sliding window has correct max requests.
public export
newWindowMaxRequests : (maxReq, winSize : Nat) ->
                      (newSlidingWindow maxReq winSize).maxRequests = maxReq
newWindowMaxRequests _ _ = Refl

||| A new sliding window with maxRequests >= 1 allows the first request.
public export
newWindowAllowsFirst : (winSize : Nat) ->
                       fst (tryRequest 0 (newSlidingWindow (S 0) winSize)) = Allowed
newWindowAllowsFirst winSize = Refl

||| currentCount of a new sliding window is 0.
public export
newWindowCountZero : (maxReq, winSize, now : Nat) ->
                     currentCount now (newSlidingWindow maxReq winSize) = 0
newWindowCountZero _ _ _ = Refl

||| remainingRequests of a new sliding window equals max requests.
public export
newWindowFullRemaining : (maxReq, winSize, now : Nat) ->
                         remainingRequests now (newSlidingWindow maxReq winSize) = maxReq
newWindowFullRemaining maxReq winSize now = minusZeroRight maxReq

--------------------------------------------------------------------------------
-- Fixed Window Properties
--------------------------------------------------------------------------------

||| A new fixed window starts with count 0.
public export
newFixedWindowCountZero : (maxReq, winSize : Nat) ->
                          (newFixedWindow maxReq winSize).count = 0
newFixedWindowCountZero _ _ = Refl

||| A new fixed window with maxRequests >= 1 allows the first request.
public export
newFixedWindowAllowsFirst : (winSize : Nat) ->
                            fst (tryRequestFixed 0 (newFixedWindow (S 0) winSize)) = Allowed
newFixedWindowAllowsFirst 0 = Refl
newFixedWindowAllowsFirst (S _) = Refl

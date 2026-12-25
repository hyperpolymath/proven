-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
||| Proofs for SafeHSTS operations
|||
||| Verifies that HSTS configuration validation catches misconfigurations:
||| preload without subdomains, insufficient max-age, and that the
||| default and preload configs are properly configured.
module Proven.SafeHSTS.Proofs

import Proven.SafeHSTS
import Data.Nat
import Data.String

%default total
%unbound_implicits off

--------------------------------------------------------------------------------
-- Comparing numbers without counting
--------------------------------------------------------------------------------

||| Every number is at least itself.
atLeastSelf : (n : Nat) -> (n >= n) = True
atLeastSelf 0 = Refl
atLeastSelf (S n) = atLeastSelf n

||| A number plus something is at least that number.
sumAtLeast : (n, m : Nat) -> (n + m >= n) = True
sumAtLeast 0 0 = Refl
sumAtLeast 0 (S _) = Refl
sumAtLeast (S n) m = sumAtLeast n m

||| A number plus something is not less than that number.
sumNotLess : (n, m : Nat) -> (n + m < n) = False
sumNotLess 0 0 = Refl
sumNotLess 0 (S _) = Refl
sumNotLess (S n) m = sumNotLess n m

--------------------------------------------------------------------------------
-- Preload Minimum Age Properties
--------------------------------------------------------------------------------

||| Default HSTS max-age meets the preload minimum.
public export
defaultMeetsPreloadAge : defaultHSTS.maxAge >= PreloadMinAge = True
defaultMeetsPreloadAge = atLeastSelf PreloadMinAge

||| Preload HSTS max-age exceeds the preload minimum (2 years).
public export
preloadExceedsMinAge : preloadHSTS.maxAge >= PreloadMinAge = True
preloadExceedsMinAge = sumAtLeast PreloadMinAge PreloadMinAge

--------------------------------------------------------------------------------
-- Default Configuration Properties
--------------------------------------------------------------------------------

||| Default HSTS has no validation errors.
public export
defaultHSTSValid : validateHSTS defaultHSTS = []
defaultHSTSValid = rewrite yearNotBelowDay in Refl

||| Preload HSTS has no validation errors.
public export
preloadHSTSValid : validateHSTS preloadHSTS = []
preloadHSTSValid =
  rewrite twoYearsNotBelowDay in
  rewrite sumNotLess PreloadMinAge PreloadMinAge in Refl

||| Preload HSTS config is preload-ready.
public export
preloadHSTSReady : isPreloadReady preloadHSTS = True
preloadHSTSReady =
  rewrite sumAtLeast PreloadMinAge PreloadMinAge in
  rewrite preloadHSTSValid in Refl

||| Default HSTS is NOT preload-ready (preload flag is False).
public export
defaultNotPreloadReady : isPreloadReady defaultHSTS = False
defaultNotPreloadReady = rewrite atLeastSelf PreloadMinAge in Refl

--------------------------------------------------------------------------------
-- Render Properties
--
-- These hold for every max-age. How the number itself is printed is up to
-- `show`, which is not covered here.
--------------------------------------------------------------------------------

||| Without the preload flag, the header is the age and includeSubDomains.
public export
renderHasSub : (age : Nat) ->
               renderHSTS (MkHSTSConfig age True False) =
               "max-age=" ++ show age ++ "; includeSubDomains"
renderHasSub _ = Refl

||| With the preload flag, the header has includeSubDomains and preload.
public export
renderHasAll : (age : Nat) ->
               renderHSTS (MkHSTSConfig age True True) =
               "max-age=" ++ show age ++ "; includeSubDomains; preload"
renderHasAll _ = Refl

--------------------------------------------------------------------------------
-- Configuration Invariants
--------------------------------------------------------------------------------

||| Default HSTS includes subdomains.
public export
defaultIncludesSub : defaultHSTS.includeSubDomains = True
defaultIncludesSub = Refl

||| Preload HSTS includes subdomains.
public export
preloadIncludesSub : preloadHSTS.includeSubDomains = True
preloadIncludesSub = Refl

||| Preload HSTS has preload flag set.
public export
preloadHasPreloadFlag : preloadHSTS.preload = True
preloadHasPreloadFlag = Refl

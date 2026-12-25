-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
||| Proofs for SafeOTP operations
|||
||| Verifies properties of OTP token validation: constant-time comparison
||| reflexivity, divisor correctness, and time counter computation safety.
module Proven.SafeOTP.Proofs

import Proven.SafeOTP
import Data.So
import Data.Nat
import Data.String
import Data.List

%default total
%unbound_implicits off

--------------------------------------------------------------------------------
-- Digit Divisor Properties
--------------------------------------------------------------------------------

||| 6-digit divisor is 10^6.
public export
digits6Divisor : digitsDivisor Digits6 = 1000000
digits6Divisor = Refl

||| 8-digit divisor is 10^8.
public export
digits8Divisor : digitsDivisor Digits8 = 100000000
digits8Divisor = Refl

--------------------------------------------------------------------------------
-- Constant-Time Comparison Properties
--------------------------------------------------------------------------------

||| OWED: `constantTimeCompare` is reflexive — `constantTimeCompare s s
||| = True` for every `String s`. Witnessed operationally by the
||| implementation: the `length as /= length bs` guard collapses to
||| `False`, then the inner `go` helper folds `(acc && x == y)` over
||| the unpacked list with `x == y` true at every position.
|||
||| Held back by Idris2 0.8.0 not reducing two stacked String/Char
||| primitives at the type level: (1) `unpack` is FFI-bound, so
||| `unpack s = unpack s` does not type-level normalise for abstract
||| `s` (same blocker family as SafeChecksum's String-FFI OWED set);
||| (2) `(==) : Char -> Char -> Bool` is a primitive whose `c == c =
||| True` lemma is not exposed as a definitional Refl in Idris2 0.8.0
||| (same blocker family as `Boj.SafetyLemmas.charEqSym` in boj-server,
||| where it is discharged as a class-(J) axiom `%unsafe believe_me`).
||| Discharge once a `Data.String` / `Data.Char` reflective tactic is
||| available, or by introducing a class-(J) `charEqRefl` axiom and a
||| per-list induction lemma over `go`.
|||
||| Checked 2026-12-25: no proof and no counterexample. Two things stand in
||| the way, and neither is a missing library lemma. `==` on `Char` is a
||| primitive that Idris2 does not compute on a variable, so `c == c = True`
||| has no proof without an axiom. And the loop `go` is local to the
||| function, so a proof file cannot name it to do the induction. Closing
||| this needs `go` moved to the top level of the run-time module and one
||| stated assumption about `Char`; both are outside a proof-only change.
export
0 constantTimeCompareRefl : (s : String) -> constantTimeCompare s s = True

||| OWED: `constantTimeCompare` is symmetric —
||| `constantTimeCompare a b = constantTimeCompare b a` for all
||| Strings. Witnessed operationally by the implementation: both the
||| `length as /= length bs` guard and the per-position `x == y`
||| comparison in `go` are themselves symmetric (length equality is
||| symmetric; `Char` equality is symmetric).
|||
||| Held back by Idris2 0.8.0 not reducing `unpack` at the type level
||| (FFI-bound primitive), and by `prim__eq_Char` not exposing a
||| `charEqSym : (x, y : Char) -> (x == y) = (y == x)` Refl lemma.
||| Same blocker family as `constantTimeCompareRefl`. Discharge once a
||| `Data.String` reflective tactic is available, or via a class-(J)
||| `charEqSym` axiom paired with a per-list induction over `go`.
export
0 constantTimeCompareSym : (a, b : String) -> constantTimeCompare a b = constantTimeCompare b a

||| Empty strings compare equal.
public export
emptyStringsEqual : constantTimeCompare "" "" = True
emptyStringsEqual = Refl

--------------------------------------------------------------------------------
-- TOTP Validation Properties
--------------------------------------------------------------------------------

||| OWED: an OTP code validates against a singleton list containing
||| itself — `validateTOTPCode code [code] = True`. By definitional
||| unfolding, `validateTOTPCode code [code]` reduces to
||| `any (\e => constantTimeCompare code.code e.code) [code]` and
||| then to `constantTimeCompare code.code code.code || False`, which
||| is `True` iff `constantTimeCompare` is reflexive.
|||
||| Held back by the same blockers as `constantTimeCompareRefl`
||| (String/Char primitive opacity in Idris2 0.8.0): this claim is a
||| direct downstream corollary and cannot be discharged until
||| `constantTimeCompareRefl` is. Discharge follows immediately once
||| `constantTimeCompareRefl` is in scope, by `rewrite` on the head of
||| the `||`.
export
0 codeValidatesAgainstSelf : (code : OTPCode) -> validateTOTPCode code [code] = True

||| TOTP validation accepts a code that matches anywhere in the candidate
||| list. Proved: `validateTOTPCode` unfolds to exactly the hypothesis, so
||| the proof is the hypothesis. Was OWED until 2026-12-25.
export
codeInListValidates : (code : OTPCode) -> (codes : List OTPCode) ->
                        any (\e => constantTimeCompare code.code e.code) codes = True ->
                        validateTOTPCode code codes = True
codeInListValidates _ _ prf = prf

||| OWED: HOTP validation of identical codes succeeds —
||| `validateHOTPCode code code = True`. By definition
||| `validateHOTPCode submitted expected = constantTimeCompare
||| submitted.code expected.code`, so identical inputs reduce to
||| `constantTimeCompare code.code code.code`, which is `True` by
||| `constantTimeCompareRefl`.
|||
||| Held back by the same blockers as `constantTimeCompareRefl`
||| (String/Char primitive opacity in Idris2 0.8.0). Discharge
||| follows immediately once `constantTimeCompareRefl` is in scope.
export
0 identicalHOTPValid : (code : OTPCode) -> validateHOTPCode code code = True

||| Validation against empty list always fails.
public export
validateEmptyListFails : (code : OTPCode) -> validateTOTPCode code [] = False
validateEmptyListFails _ = Refl

--------------------------------------------------------------------------------
-- Time Counter Properties
--------------------------------------------------------------------------------

||| Time counter with zero period returns 0 (division by zero guard).
public export
timeCounterZeroPeriod : (t : Integer) -> timeCounter t 0 = 0
timeCounterZeroPeriod _ = Refl

||| Default TOTP period is 30 seconds.
public export
defaultPeriodIs30 : defaultTOTP.period = 30
defaultPeriodIs30 = Refl

||| Default TOTP skew is 1 step.
public export
defaultSkewIs1 : defaultTOTP.skew = 1
defaultSkewIs1 = Refl

||| Recommended TOTP uses SHA256 (stronger than default SHA1).
public export
recommendedUsesSHA256 : recommendedTOTP.algorithm = HMACSHA256
recommendedUsesSHA256 = Refl

--------------------------------------------------------------------------------
-- Secret Construction Properties
--------------------------------------------------------------------------------

||| Empty byte list is rejected as a secret (too short).
public export
emptySecretRejected : mkSecret [] = Nothing
emptySecretRejected with (choose (length (the (List Nat) []) >= MinSecretBytes))
  _ | Left prf = case prf of Oh impossible
  _ | Right _ = Refl


||| Minimum secret length is 16 bytes (128 bits per RFC 4226).
public export
minSecretIs16 : MinSecretBytes = 16
minSecretIs16 = Refl

--------------------------------------------------------------------------------
-- What follows from reflexivity
--------------------------------------------------------------------------------

||| `codeValidatesAgainstSelf` follows from reflexivity of
||| `constantTimeCompare`. Proved. Reflexivity is taken as an argument
||| here, so this rests on nothing that is OWED; `codeValidatesAgainstSelf`
||| itself stays OWED until `constantTimeCompareRefl` has a proof.
public export
codeValidatesAgainstSelfFrom : ((s : String) -> constantTimeCompare s s = True) ->
                               (code : OTPCode) -> validateTOTPCode code [code] = True
codeValidatesAgainstSelfFrom refl code = rewrite refl code.code in Refl

||| `identicalHOTPValid` follows from reflexivity in the same way.
public export
identicalHOTPValidFrom : ((s : String) -> constantTimeCompare s s = True) ->
                         (code : OTPCode) -> validateHOTPCode code code = True
identicalHOTPValidFrom refl code = refl code.code

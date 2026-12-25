-- SPDX-License-Identifier: MPL-2.0
-- SPDX-FileCopyrightText: 2025 Hyperpolymath
module SafePasswordProps

import Proven.Core
import Proven.SafePassword
import KnownDefects
import Data.List
import System

%default total

-- The real API: `validatePassword : (policy : PasswordPolicy) -> RawPassword
-- -> Either (List PolicyViolation) (ValidPassword policy)` and the Bool
-- decision `isValidPassword policy s = null (checkPolicy policy s)`.
-- The uppercase/lowercase/digit/symbol requirements exist only in
-- `strictPolicy` (min length 12), so the properties use that policy.
-- `checkPolicy` works over `unpack`, which does not reduce at the type
-- level, so policy properties are execution checks.

||| OWED: under strictPolicy, every accepted password has at least Fair
||| strength, for `strength = quickStrengthCheck` (a 12+ char password using
||| all four character classes has ~78 bits of pool entropy before pattern
||| penalties; observed Strong/VeryStrong on sampled inputs). Blocked by:
||| `quickStrengthCheck`/`analyzeStrength` are `covering`, so no total
||| definition here can mention them, even in a type; the proposition is
||| therefore named as a family over the strength function, to be
||| instantiated at `quickStrengthCheck`. (The runner below, which runs
||| them on finite inputs, is annotated `covering` for that reason.)
||| `checkPolicy` also goes through `unpack`. This names the proposition; it is not a witness.
public export
StrictValidHasMinStrengthObligation : (String -> StrengthLevel) -> Type
StrictValidHasMinStrengthObligation strength =
  (s : String) -> isValidPassword strictPolicy s = True ->
  (strength s >= Fair) = True

||| OWED: hashing never yields the plaintext, and hashing is deterministic
||| for a fixed salt. Blocked by: the library has no pure or salt-taking
||| hash entry point -- `hashPasswordArgon2id`/`Bcrypt`/`Scrypt` are bodyless
||| `export` FFI stubs returning `IO HashedPassword`, and the salt is chosen
||| inside them -- so neither property can be stated against the current
||| API. Named here as the specification a future pure
||| `hashWithSalt : String -> String -> String` (password, salt) must meet.
||| This names the proposition; it is not a witness.
public export
HashWithSaltSpecObligation : (String -> String -> String) -> Type
HashWithSaltSpecObligation hashWithSalt =
  ((p, salt : String) -> Not (hashWithSalt p salt = p),
   (p, salt : String) -> (q : String) -> p = q ->
     hashWithSalt p salt = hashWithSalt q salt)

private
check : String -> Bool -> IO ()
check label True = putStrLn ("PASS (execution): " ++ label)
check label False = do
  putStrLn ("FAIL: " ++ label)
  exitFailure

||| Run `validatePassword strictPolicy` and test the violation list.
||| Only used on inputs expected to be rejected (see the defect note below).
private
rejectedWith : (List PolicyViolation -> Bool) -> String -> Bool
rejectedWith p s = case validatePassword strictPolicy (MkRawPassword s) of
  Left vs => p vs
  Right _ => False

private
isMissingUpper, isMissingLower, isMissingDigit, isMissingSymbol, isTooShort
  : PolicyViolation -> Bool
isMissingUpper MissingUppercase = True
isMissingUpper _ = False
isMissingLower MissingLowercase = True
isMissingLower _ = False
isMissingDigit MissingDigit = True
isMissingDigit _ = False
isMissingSymbol MissingSymbol = True
isMissingSymbol _ = False
isTooShort (TooShort _ _) = True
isTooShort _ = False

private
isKeyboard, isRepeated, isDate : Pattern -> Bool
isKeyboard (KeyboardPattern _) = True
isKeyboard _ = False
isRepeated (RepeatedPattern _ _) = True
isRepeated _ = False
isDate (DatePattern _) = True
isDate _ = False

private
isSequentialPattern : Pattern -> Bool
isSequentialPattern (SequentialChars _) = True
isSequentialPattern _ = False

||| Crack time below one day (86400 s).
private
underADay : CrackTime -> Bool
underADay Instant = True
underADay (Seconds _) = True
underADay (Minutes _) = True
underADay (Hours _) = True
underADay _ = False

||| Crack time above 1000 years (ten centuries or `Never`).
private
overAMillennium : CrackTime -> Bool
overAMillennium (Centuries n) = n >= 10
overAMillennium Never = True
overAMillennium _ = False

||| Run `validatePassword defaultPolicy` and test the violation list.
private
defaultRejectedWith : (List PolicyViolation -> Bool) -> String -> Bool
defaultRejectedWith p s = case validatePassword defaultPolicy (MkRawPassword s) of
  Left vs => p vs
  Right _ => False

||| Test runner for password properties
export covering
runPasswordProperties : IO ()
runPasswordProperties = do
  putStrLn "SafePassword Property Tests"
  putStrLn "==========================="
  check "strong password accepted by strictPolicy (isValidPassword)"
    (isValidPassword strictPolicy "Str0ng!Pass#2024")
  check "weak password rejected as too short"
    (rejectedWith (any isTooShort) "weak")
  check "password without uppercase rejected (MissingUppercase)"
    (rejectedWith (any isMissingUpper) "lowercase123!")
  check "password without lowercase rejected (MissingLowercase)"
    (rejectedWith (any isMissingLower) "UPPERCASE123!")
  check "password without digit rejected (MissingDigit)"
    (rejectedWith (any isMissingDigit) "NoDigitsHere!")
  check "password without symbol rejected (MissingSymbol)"
    (rejectedWith (any isMissingSymbol) "NoSpecial123")
  check "each single-class omission yields exactly that class violation"
    (rejectedWith (\vs => length vs == 1) "lowercase123!" &&
     rejectedWith (\vs => length vs == 1) "UPPERCASE123!" &&
     rejectedWith (\vs => length vs == 1) "NoDigitsHere!" &&
     rejectedWith (\vs => length vs == 1) "NoSpecial123")
  -- Regression (fixed): an accepted password used to evaluate a bodyless
  -- `trustCheckPolicy` and abort at runtime; MeetsPolicy now carries the
  -- erased evidence checkPolicy policy password = [] (decideMeetsPolicy).
  putStrLn "running: validatePassword strictPolicy accepts \"Str0ng!Pass#2024\""
  check "strong password accepted by validatePassword"
    (case validatePassword strictPolicy (MkRawPassword "Str0ng!Pass#2024") of
       Right _ => True
       Left _ => False)
  -- Moved from the retired tests/unit/SafePasswordUnit.idr. Its NISTPolicy
  -- is `defaultPolicy` ("NIST SP 800-63B inspired"), isCommonPassword is
  -- `isCommonPattern`, and estimateCrackTime is the `crackTime` field of
  -- `analyzeStrength`.
  check "defaultPolicy (NIST) accepts MyStr0ng!Pass and rejects weak as too short"
    (isValidPassword defaultPolicy "MyStr0ng!Pass" &&
     defaultRejectedWith (any isTooShort) "weak")
  -- The unit file expected NIST to reject a digit-free password; the policy
  -- deliberately sets requireDigit = False ("NIST doesn't require
  -- complexity"), so the expectation is corrected to acceptance.
  check "defaultPolicy (NIST) does not require a digit: NoDigitsHere! accepted"
    (isValidPassword defaultPolicy "NoDigitsHere!")
  check "quickStrengthCheck rates password as VeryWeak"
    (quickStrengthCheck "password" == VeryWeak)
  -- The unit file's top level was Strong; the scale now has VeryStrong
  -- above it, so the claim is checked as "at least Strong".
  check "quickStrengthCheck rates xK9$mN2@pL5!qR8# at least Strong"
    (quickStrengthCheck "xK9$mN2@pL5!qR8#" >= Strong)
  check "detectPatterns finds keyboard (qwerty123), repeated (aaaaaa) and date (19901225) patterns"
    (any isKeyboard (detectPatterns "qwerty123") &&
     any isRepeated (detectPatterns "aaaaaa") &&
     any isDate (detectPatterns "19901225"))
  check "isCommonPattern: password, 123456, qwerty common; xK9$mN2@pL5!qR8#vB not"
    (isCommonPattern "password" && isCommonPattern "123456" &&
     isCommonPattern "qwerty" && not (isCommonPattern "xK9$mN2@pL5!qR8#vB"))
  check "crack time: password under a day, xK9$mN2@pL5!qR8#vB7& over 1000 years"
    (underADay (crackTime (analyzeStrength "password")) &&
     overAMillennium (crackTime (analyzeStrength "xK9$mN2@pL5!qR8#vB7&")))
  check "calculateEntropy password < calculateEntropy xK9$mN2@pL5!qR8#"
    (calculateEntropy "password" < calculateEntropy "xK9$mN2@pL5!qR8#")
  -- Moved from the retired unit file; each reproduces a library defect
  -- today and is a strict expected failure (see KnownDefects).
  knownDefect PasswordCommonRatedFair
    "quickStrengthCheck rates Password1 (a listed common password) as Weak"
    (quickStrengthCheck "Password1" == Weak)
  knownDefect PasswordLeetSpeakUndetected
    "quickStrengthCheck rates MyP@ssw0rd! (leet-speak of password) as Fair"
    (quickStrengthCheck "MyP@ssw0rd!" == Fair)
  knownDefect PasswordShortSequenceUndetected
    "detectPatterns finds a sequential run in abc123"
    (any isSequentialPattern (detectPatterns "abc123"))
  putStrLn ""

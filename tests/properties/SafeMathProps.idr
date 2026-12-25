-- SPDX-License-Identifier: MPL-2.0
-- SPDX-FileCopyrightText: 2025 Hyperpolymath
module SafeMathProps

import Proven.Core
import Proven.SafeMath
import Data.List
import System

%default total

||| These are universal definitional proofs of the actual Maybe-returning API.
prop_divByZeroFails : (x : Integer) -> safeDiv x 0 = Nothing
prop_divByZeroFails x = Refl

prop_modByZeroFails : (x : Integer) -> safeMod x 0 = Nothing
prop_modByZeroFails x = Refl

-- The former safeAdd/safeSub/safeNegate names and Boolean-as-Type statements
-- did not describe this API. General arithmetic and bounds theorems remain
-- proof obligations; the following finite executions do not discharge them.
samples : List Integer
samples = [minInt64, minInt64 + 1, -1024, -2, -1, 0, 1, 2, 1024,
           maxInt64 - 1, maxInt64]

check : String -> Bool -> IO ()
check label True = putStrLn ("PASS (execution): " ++ label)
check label False = do
  putStrLn ("FAIL: " ++ label)
  exitFailure

export
runMathProperties : IO ()
runMathProperties = do
  check "checked addition commutes on boundary corpus"
    (all (\x => all (\y => addChecked x y == addChecked y x) samples) samples)
  check "checked addition/subtraction zero"
    (all (\x => addChecked x 0 == Just x && subChecked x 0 == Just x) samples)
  check "division by one"
    (all (\x => safeDiv x 1 == Just x) samples)
  check "zero denominators"
    (all (\x => safeDiv x 0 == Nothing && safeMod x 0 == Nothing) samples)
  check "positive modulo denominator: quotient/remainder identity"
    (all (\x => all (\d => case (safeDiv x d, safeMod x d) of
                           (Just q, Just r) => x == q * d + r && r >= 0 && r < d
                           _ => False) [1, 2, 7, 1024]) samples)
  check "overflow and underflow refused"
    (addChecked maxInt64 1 == Nothing && subChecked minInt64 1 == Nothing &&
     mulChecked maxInt64 2 == Nothing && mulChecked minInt64 (-1) == Nothing)
  check "absolute value boundary"
    (absSafe minInt64 == Nothing && absClamped minInt64 == maxInt64 &&
     all (\x => case absSafe x of
                  Nothing => x == minInt64
                  Just n => n >= 0) samples)
  check "checked negate boundary and involution"
    (negateInt64 minInt64 == Nothing &&
     all (\x => case negateInt64 x of
                  Nothing => x == minInt64
                  Just n => negateInt64 n == Just x) samples)
  check "percentage construction rejects out-of-range input"
    (case (toPercentage 0, toPercentage 100, toPercentage 101) of
       (Just lo, Just hi, Nothing) => percentageValue lo == 0 && percentageValue hi == 100
       _ => False)
  check "clamping boundaries"
    (all (\x => let y = clamp (-10) 10 x in y >= -10 && y <= 10) samples)
  -- Exact values (moved from the retired tests/unit/SafeMathUnit.idr, whose
  -- safeAdd/safeSub/safeMul/safeAbs/safeNegate names are now addChecked,
  -- subChecked, mulChecked, absSafe and negateInt64).
  check "checked add/sub/mul exact values: 1+2=3, -5+10=5, 10-3=7, 5-5=0, 0-100=-100, 6*7=42, 0*999=0, -3*4=-12"
    (addChecked 1 2 == Just 3 && addChecked (-5) 10 == Just 5 &&
     subChecked 10 3 == Just 7 && subChecked 5 5 == Just 0 &&
     subChecked 0 100 == Just (-100) &&
     mulChecked 6 7 == Just 42 && mulChecked 0 999 == Just 0 &&
     mulChecked (-3) 4 == Just (-12))
  check "safeDiv/safeMod exact values: 10/2=5, 0/5=0, 7/3=2, 10 mod 3=1, 15 mod 5=0"
    (safeDiv 10 2 == Just 5 && safeDiv 0 5 == Just 0 && safeDiv 7 3 == Just 2 &&
     safeMod 10 3 == Just 1 && safeMod 15 5 == Just 0)
  check "absSafe and negateInt64 exact values: |5|=5, |-5|=5, |0|=0, -(5)=-5, -(-5)=5, -(0)=0"
    (absSafe 5 == Just 5 && absSafe (-5) == Just 5 && absSafe 0 == Just 0 &&
     negateInt64 5 == Just (-5) && negateInt64 (-5) == Just 5 &&
     negateInt64 0 == Just 0)
  putStrLn "Two definitional zero-denominator proofs typechecked; other checks are finite execution."

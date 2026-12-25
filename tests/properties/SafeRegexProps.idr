-- SPDX-License-Identifier: MPL-2.0
-- SPDX-FileCopyrightText: 2025 Hyperpolymath
module SafeRegexProps

import Proven.Core
import Proven.SafeRegex
import KnownDefects
import Proven.SafeString.Escape
import Data.Either
import System

%default total

-- The real API: `regex : String -> Either RegexError SafeRegex` (parse, then
-- reject patterns whose complexity analysis fails the normal safety level),
-- `match`/`test`/`testFull`, `hasRedosRisk`, and `escapeRegex` (which lives
-- in Proven.SafeString.Escape, not SafeRegex). There is no `compileRegex`
-- and no `ValidRegex`. The parser and matcher run over `unpack`, which does
-- not reduce at the type level, so compile/match properties are execution
-- checks.

||| Property: `test` agrees with `match`'s matched flag, for every regex and
||| input (replaces the orphan's `match r s = match r s`, which held for any
||| function).
prop_testAgreesWithMatch : (sr : SafeRegex) -> (s : String) ->
                           test sr s = (match sr s).matched
prop_testAgreesWithMatch sr s = Refl

||| OWED: escaping never shortens a string. Blocked by: `escapeRegex` is
||| `pack . go . unpack`, and `length`/`pack`/`unpack` on String do not reduce
||| on abstract input. This names the proposition; it is not a witness.
public export
EscapePreservesLengthObligation : Type
EscapePreservesLengthObligation =
  (s : String) -> LTE (length s) (length (escapeRegex s))

||| OWED: an escaped string compiles and matches exactly the original string.
||| Blocked by: the parser and matcher are fuel-driven over `unpack`, which
||| does not reduce on abstract input. This names the proposition; it is not
||| a witness.
public export
EscapeMatchesLiterallyObligation : Type
EscapeMatchesLiterallyObligation =
  (s : String) -> (sr : SafeRegex) -> regex (escapeRegex s) = Right sr ->
  testFull sr s = True

private
check : String -> Bool -> IO ()
check label True = putStrLn ("PASS (execution): " ++ label)
check label False = do
  putStrLn ("FAIL: " ++ label)
  exitFailure

private
compiles : String -> Bool
compiles = isRight . regex

||| The pattern parses and its complexity analysis has the given level.
private
levelIs : String -> ComplexityLevel -> Bool
levelIs p l = case analyzePattern p of
  Right a => a.level == l
  Left _ => False

||| A pre-built pattern is available and matches the input.
private
prebuiltMatches : Either RegexError SafeRegex -> String -> Bool
prebuiltMatches (Right sr) s = test sr s
prebuiltMatches (Left _) _ = False

||| The pattern compiles and `safeMatch` accepts the input and finds a match.
private
safeMatchFinds : String -> String -> Bool
safeMatchFinds p s = case regex p of
  Right sr => case safeMatch sr s of
    Right r => r.matched
    Left _ => False
  Left _ => False

private
escapeCorpus : List String
escapeCorpus = ["", "abc", "a.b", "1+1=2", "(x)", "[a-z]*", "^$|\\", "{3}?"]

||| Test runner for regex properties
export
runRegexProperties : IO ()
runRegexProperties = do
  putStrLn "SafeRegex Property Tests"
  putStrLn "========================"
  putStrLn "prop_testAgreesWithMatch: PASS (proven by type, all regexes/inputs)"
  check "simple regex compiles" (compiles "hello")
  check "character class regex compiles" (compiles "[a-z]+")
  check "unbalanced parentheses rejected" (not (compiles "(hello"))
  check "unbalanced brackets rejected" (not (compiles "[abc"))
  check "invalid escape \\q rejected" (not (compiles "\\q"))
  check "ReDoS pattern (a+)+$ rejected and flagged"
    (not (compiles "(a+)+$") && hasRedosRisk "(a+)+$")
  check "anchored regex compiles and matches only the whole word"
    (compiles "^hello$" && quickTest "^hello$" "hello" &&
     not (quickTest "^hello$" "hello world"))
  check "empty pattern compiles and matches every input"
    (compiles "" && all (quickTest "") ["", "a", "hello world"])
  check "match: positive and negative cases"
    (quickTest "[a-z]+" "123abc" && not (quickTest "[a-z]+" "123") &&
     quickTestFull "[a-z]+" "abc" && not (quickTestFull "[a-z]+" "abc1"))
  check "escaping never shortens (instances of EscapePreservesLengthObligation)"
    (all (\s => length (escapeRegex s) >= length s) escapeCorpus)
  check "escaped string matches itself literally (instances of EscapeMatchesLiterallyObligation)"
    (all (\s => quickTestFull (escapeRegex s) s) escapeCorpus &&
     not (quickTestFull (escapeRegex "a.b") "axb"))
  check "star, character set, alternation and anchors compile; [ and a leading * are rejected"
    (all compiles ["a*", "[abc]", "a|b", "^start$"] &&
     not (compiles "[") && not (compiles "*"))
  check "literal regex: matches equal and containing input, not unrelated input"
    (quickTest "hello" "hello" && quickTest "hello" "say hello" &&
     not (quickTest "hello" "world"))
  check "anchored ^[a-z]+$ accepts abc, rejects ABC and ab1"
    (quickTest "^[a-z]+$" "abc" && not (quickTest "^[a-z]+$" "ABC") &&
     not (quickTest "^[a-z]+$" "ab1"))
  check "hasRedosRisk flags (a+)+, (a|a)+ and (a*)*, but not abc or a+b+c+"
    (hasRedosRisk "(a+)+" && hasRedosRisk "(a|a)+" && hasRedosRisk "(a*)*" &&
     not (hasRedosRisk "abc") && not (hasRedosRisk "a+b+c+"))
  check "analyzePattern: abc and a+ are Linear, (a+)+ is Exponential"
    (levelIs "abc" Linear && levelIs "a+" Linear && levelIs "(a+)+" Exponential)
  check "pre-built IPv4 and UUID patterns match valid samples"
    (prebuiltMatches safeIpv4Pattern "192.168.1.1" &&
     -- hypatia: allow-next-line uuid/external -- UUID parser interoperability or rejection test vector, not an estate identifier
     prebuiltMatches safeUuidPattern "550e8400-e29b-41d4-a716-446655440000")
  check "safeMatch accepts a*b on short and 101-character input and finds the match"
    (safeMatchFinds "a*b" "aaab" && safeMatchFinds "a*b" (pack (replicate 100 'a') ++ "b"))
  check "replaceAll replaces world with universe"
    (quickReplaceAll "world" "hello world" "universe" == "hello universe")
  -- Moved from the retired unit file; each reproduces a library defect
  -- today and is a strict expected failure (see KnownDefects).
  knownDefect RegexNoBacktracking
    "pre-built email pattern matches user@example.com; ^a*ab$ matches aab"
    (prebuiltMatches safeEmailPattern "user@example.com" && quickTest "^a*ab$" "aab")
  knownDefect RegexSplitStopsAtFirstMiss "split by comma gives [a, b, c]"
    (quickSplit "," "a,b,c" == ["a", "b", "c"])
  putStrLn ""

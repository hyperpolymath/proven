-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
||| Proofs for SafeShell operations
|||
||| Verifies properties of shell command injection prevention,
||| escape correctness, and variable name validation safety.
module Proven.SafeShell.Proofs

import Proven.Core
import Proven.SafeShell
import Data.String
import Data.List

%default total

--------------------------------------------------------------------------------
-- Escape Function Properties
--------------------------------------------------------------------------------

||| escapeForShell always succeeds (returns Ok, never Err).
||| The single-quote escaping strategy is total and cannot fail.
public export
escapeAlwaysSucceeds : (s : String) -> (escaped : String ** escapeForShell s = Ok escaped)
escapeAlwaysSucceeds s =
  (pack (escapeChars (unpack s)) ** Refl)

||| Empty string escapes to a quoted empty string ''.
public export
escapeEmptyIsQuoted : escapeForShell "" = Ok "''"
escapeEmptyIsQuoted = Refl

--------------------------------------------------------------------------------
-- Escaped strings are read back unchanged
--------------------------------------------------------------------------------

||| Where a POSIX shell is while it reads one word: outside quotes, inside
||| single quotes, or just after a backslash outside quotes.
public export
data ReadMode = Unquoted | InQuotes | AfterBackslash

||| How a POSIX shell reads one word made of plain characters, single quotes and
||| backslashes. `Nothing` means that the word does not stand alone: there is an
||| unquoted metacharacter, or a quote or backslash that nothing ends.
|||
||| This is a model of the shell (POSIX 2.2.1 and 2.2.2), not the shell itself.
public export
readShellWord : ReadMode -> List Char -> Maybe (List Char)
readShellWord Unquoted [] = Just []
readShellWord InQuotes [] = Nothing
readShellWord AfterBackslash [] = Nothing
readShellWord Unquoted (c :: cs) =
  if isSingleQuote c then readShellWord InQuotes cs
  else if c == '\\' then readShellWord AfterBackslash cs
  else if isMetachar c then Nothing
  else map (c ::) (readShellWord Unquoted cs)
readShellWord InQuotes (c :: cs) =
  if isSingleQuote c then readShellWord Unquoted cs
  else map (c ::) (readShellWord InQuotes cs)
readShellWord AfterBackslash (c :: cs) =
  if isSingleQuote c then map (c ::) (readShellWord Unquoted cs)
  else if c == '\n' then readShellWord Unquoted cs
  else map (c ::) (readShellWord Unquoted cs)

||| From inside the opening quote, the shell reads the escaped text back.
escapeQuotedReadsBack : (cs : List Char) ->
                        readShellWord InQuotes (escapeQuoted cs) = Just cs
escapeQuotedReadsBack [] = Refl
escapeQuotedReadsBack (c :: cs) with (isSingleQuote c) proof isQuote
  _ | True = rewrite isQuote in rewrite escapeQuotedReadsBack cs in Refl
  _ | False = rewrite isQuote in rewrite escapeQuotedReadsBack cs in Refl

||| A shell reads an escaped string as one word, and that word is the original.
||| So every metacharacter in the original is quoted and no quote is left open.
|||
||| This replaces `escapedHasNoUnquotedMeta`, which said that
||| `containsMetachars` is False of the result. That is false for every string:
||| the result starts with a quote, and a quote is a metacharacter.
public export
escapedReadsBack : (cs : List Char) ->
                   readShellWord Unquoted (escapeChars cs) = Just cs
escapedReadsBack cs = escapeQuotedReadsBack cs

||| The same for `escapeForShell`, which packs the characters into a String.
||| Idris2 cannot see through its String primitives, so the caller supplies the
||| one fact that is needed: unpacking the packed result gives it back.
public export
escapedReadsBackString : (s, escaped : String) ->
                         escapeForShell s = Ok escaped ->
                         (packed : unpack (pack (escapeChars (unpack s))) =
                                   escapeChars (unpack s)) ->
                         readShellWord Unquoted (unpack escaped) = Just (unpack s)
escapedReadsBackString s _ Refl packed =
  rewrite packed in escapedReadsBack (unpack s)

--------------------------------------------------------------------------------
-- Variable Name Validation Properties
--------------------------------------------------------------------------------

||| Empty string is not a valid variable name.
public export
emptyNotValidVar : isValidVarName "" = False
emptyNotValidVar = Refl

||| Validation of a variable rejects empty input.
public export
validateEmptyVarFails : validateVariable "" = Err (InvalidVariable "")
validateEmptyVarFails = Refl

--------------------------------------------------------------------------------
-- Injection Detection Properties
--------------------------------------------------------------------------------

||| A list for which `null` answers True is the empty list.
nullIsEmpty : (xs : List a) -> null xs = True -> xs = []
nullIsEmpty [] _ = Refl
nullIsEmpty (_ :: _) Refl impossible

||| If isSafeForExecution answers True, detectDangerousPatterns found nothing.
||| This says only that the two functions agree, not that the command is harmless.
public export
safeCommandNoDangerousPatterns : (cmd : String) ->
                                 isSafeForExecution cmd = True ->
                                 detectDangerousPatterns cmd = []
safeCommandNoDangerousPatterns cmd prf =
  nullIsEmpty (detectDangerousPatterns cmd) prf

||| validateCommand succeeds if and only if isSafeForExecution is True.
public export
validateCommandOk : (cmd : String) -> isSafeForExecution cmd = True ->
                    validateCommand cmd = Ok cmd
validateCommandOk cmd prf = rewrite prf in Refl

||| validateCommand fails if isSafeForExecution is False.
public export
validateCommandFail : (cmd : String) -> isSafeForExecution cmd = False ->
                      validateCommand cmd = Err (InjectionDetected cmd)
validateCommandFail cmd prf = rewrite prf in Refl

--------------------------------------------------------------------------------
-- Command Building Properties
--------------------------------------------------------------------------------

||| Building args from empty list gives empty list.
public export
buildArgsEmpty : buildArgs [] = []
buildArgsEmpty = Refl

||| safeQuote on a string without metacharacters is the identity.
||| If containsMetachars s = False, safeQuote s = s.
public export
safeQuoteNoMeta : (s : String) -> containsMetachars s = False -> safeQuote s = s
safeQuoteNoMeta s prf = rewrite prf in Refl

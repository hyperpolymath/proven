-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell <j.d.a.jewell@open.ac.uk>
||| Known library defects that property checks reproduce today.
|||
||| A known defect is a strict expected failure. `knownDefect d label holds`
||| takes the CORRECT expectation `holds`, evaluated now:
|||
|||   * False: the defect still reproduces. Printed, run continues.
|||   * True:  the defect no longer reproduces. The run FAILS until the
|||            constructor is removed here and the call becomes an ordinary
|||            check, so a fix (or a behaviour change) cannot go unrecorded.
|||
||| Removing a constructor is a compile error at every remaining use, so the
||| ledger and the checks cannot drift apart silently. This mirrors the C ABI
||| status ledger (bindings/c/include/proven-abi.tsv): what is owed is named,
||| and its silent disappearance is itself a failure.
module KnownDefects

import System

%default total

public export
data KnownDefect
  = ||| Proven.SafeTOML.parseTOMLWith is a documented stub: every non-blank
    ||| document parses to the empty document, and parseValue drops array and
    ||| inline-table elements. Needs a real TOML 1.0 parser.
    TomlParserStub
  | ||| Proven.SafeYAML.Parser rejects every block mapping and block sequence
    ||| with "SyntaxError ... Empty scalar". Rejections of YAML bombs that are
    ||| written as block collections are therefore vacuous evidence.
    YamlBlockCollectionsRejected
  | ||| Proven.SafeXML.Parser never parses a DOCTYPE: billion-laughs and
    ||| external-DTD inputs are rejected only as "InvalidName '!'", not as
    ||| DTDNotAllowed, and allowDTD = True has no effect. Fail-closed by accident.
    XmlDoctypeUnparsed
  | ||| Proven.SafeCurrency.format ignores the currency's minor units:
    ||| formatNumber n precision = show n (SafeCurrency.idr), so 1000 JPY
    ||| renders as yen sign + "1000.0" instead of yen sign + "1000". Found while moving
    ||| the retired tests/unit/SafeCurrencyUnit.idr checks.
    CurrencyFormatIgnoresPrecision
  | ||| Proven.SafeCurrency.allocate rounds every share down and drops the
    ||| remainder: allocate [1,1,1] of 100 USD cents gives [33,33,33] (sum
    ||| 99), not [34,33,33]. `split 3` distributes it correctly.
    CurrencyAllocateDropsRemainder
  | ||| Proven.SafePassword.Strength rates "Password1", which is on the
    ||| library's own common-password list, as Fair (score 70 - 30 = 40),
    ||| so it meets requiredLevel BasicAccount.
    PasswordCommonRatedFair
  | ||| Proven.SafePassword.Strength never emits the DictionaryWord or
    ||| LeetSpeak patterns it declares: "MyP@ssw0rd!" (leet-speak of
    ||| "password") is rated VeryStrong with no patterns.
    PasswordLeetSpeakUndetected
  | ||| Proven.SafePassword.Strength.detectPatterns lists only 4-character
    ||| sequences, though SequentialChars is documented as "abc, 123, etc.":
    ||| "abc123" yields no SequentialChars pattern.
    PasswordShortSequenceUndetected
  | ||| Proven.SafeRegex's matcher never backtracks: Seq commits to the first
    ||| success of its left part and greedy quantifiers never give characters
    ||| back (Matcher.idr), so ^a*ab$ fails on "aab" and the pre-built email
    ||| pattern fails on user@example.com.
    RegexNoBacktracking
  | ||| Proven.SafeRegex split ends at the first position without a match
    ||| instead of advancing: splitting "a,b,c" on "," gives ["a,b,c"].
    RegexSplitStopsAtFirstMiss
  | ||| Proven.SafeSQL.Builder.safeUpdate emits the literal word `condition`
    ||| after WHERE instead of the key column and its placeholder.
    SqlUpdateWhereLiteralCondition
  | ||| Proven.SafeSQL.Builder.safeDelete emits `WHERE $1`, with no column or
    ||| operator.
    SqlDeleteWhereMissingColumn
  | ||| Proven.SafeSQL.validate runs the user-input heuristic over the query's
    ||| own SQL (double quotes, `*`, INSERT/UPDATE/DELETE count as dangerous),
    ||| so it rejects queries the library itself builds.
    SqlValidateRejectsOwnQueries
  | ||| Proven.SafeString.stringToBytes maps each Char to its low byte
    ||| (cast . ord) instead of UTF-8, so non-ASCII strings become invalid
    ||| UTF-8. The same function is copied in FFI/SafeChecksum.idr.
    StringToBytesTruncatesCodePoints

public export
defectId : KnownDefect -> String
defectId TomlParserStub = "toml-parser-stub"
defectId YamlBlockCollectionsRejected = "yaml-block-collections-rejected"
defectId XmlDoctypeUnparsed = "xml-doctype-unparsed"
defectId CurrencyFormatIgnoresPrecision = "currency-format-ignores-precision"
defectId CurrencyAllocateDropsRemainder = "currency-allocate-drops-remainder"
defectId PasswordCommonRatedFair = "password-common-rated-fair"
defectId PasswordLeetSpeakUndetected = "password-leetspeak-undetected"
defectId PasswordShortSequenceUndetected = "password-short-sequence-undetected"
defectId RegexNoBacktracking = "regex-no-backtracking"
defectId RegexSplitStopsAtFirstMiss = "regex-split-stops-at-first-miss"
defectId SqlUpdateWhereLiteralCondition = "sql-update-where-literal-condition"
defectId SqlDeleteWhereMissingColumn = "sql-delete-where-missing-column"
defectId SqlValidateRejectsOwnQueries = "sql-validate-rejects-own-queries"
defectId StringToBytesTruncatesCodePoints = "string-to-bytes-truncates-code-points"

||| Every ledger entry, for the end-of-run report.
public export
allKnownDefects : List KnownDefect
allKnownDefects = [TomlParserStub, YamlBlockCollectionsRejected, XmlDoctypeUnparsed,
                   CurrencyFormatIgnoresPrecision, CurrencyAllocateDropsRemainder,
                   PasswordCommonRatedFair, PasswordLeetSpeakUndetected,
                   PasswordShortSequenceUndetected, RegexNoBacktracking,
                   RegexSplitStopsAtFirstMiss, SqlUpdateWhereLiteralCondition,
                   SqlDeleteWhereMissingColumn, SqlValidateRejectsOwnQueries,
                   StringToBytesTruncatesCodePoints]

||| Strict expected failure; see the module documentation.
export
knownDefect : KnownDefect -> String -> Bool -> IO ()
knownDefect d label False =
  putStrLn ("KNOWN DEFECT (reproduces) [" ++ defectId d ++ "]: " ++ label)
knownDefect d label True = do
  putStrLn ("FAIL: known defect [" ++ defectId d ++ "] no longer reproduces: " ++ label)
  putStrLn "      Remove it from tests/properties/KnownDefects.idr and make this an ordinary check."
  exitFailure

export
reportKnownDefects : IO ()
reportKnownDefects = do
  putStrLn ("Known defects still reproducing (strict): " ++ show (length allKnownDefects))
  traverse_ (\d => putStrLn ("  - " ++ defectId d)) allKnownDefects

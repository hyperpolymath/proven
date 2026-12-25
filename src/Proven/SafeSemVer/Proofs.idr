-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
||| Proofs for SafeSemVer operations
|||
||| Verifies SemVer spec compliance: bump operations clear prerelease,
||| stable versions have major >= 1, and ordering properties hold.
module Proven.SafeSemVer.Proofs

import Proven.SafeSemVer
import Data.Nat
import Data.List

%default total
%unbound_implicits off

--------------------------------------------------------------------------------
-- Bump Operation Properties
--------------------------------------------------------------------------------

||| bumpMajor clears prerelease tags (SemVer spec section 8).
public export
bumpMajorClearsPre : (v : SemVer) -> (bumpMajor v).prerelease = []
bumpMajorClearsPre (MkSemVer _ _ _ _ _) = Refl

||| bumpMinor clears prerelease tags (SemVer spec section 7).
public export
bumpMinorClearsPre : (v : SemVer) -> (bumpMinor v).prerelease = []
bumpMinorClearsPre (MkSemVer _ _ _ _ _) = Refl

||| bumpPatch clears prerelease tags (SemVer spec section 6).
public export
bumpPatchClearsPre : (v : SemVer) -> (bumpPatch v).prerelease = []
bumpPatchClearsPre (MkSemVer _ _ _ _ _) = Refl

||| bumpMajor clears build metadata.
public export
bumpMajorClearsBuild : (v : SemVer) -> (bumpMajor v).build = []
bumpMajorClearsBuild (MkSemVer _ _ _ _ _) = Refl

||| bumpMinor clears build metadata.
public export
bumpMinorClearsBuild : (v : SemVer) -> (bumpMinor v).build = []
bumpMinorClearsBuild (MkSemVer _ _ _ _ _) = Refl

||| bumpPatch clears build metadata.
public export
bumpPatchClearsBuild : (v : SemVer) -> (bumpPatch v).build = []
bumpPatchClearsBuild (MkSemVer _ _ _ _ _) = Refl

||| bumpMajor resets minor to 0.
public export
bumpMajorResetsMinor : (v : SemVer) -> (bumpMajor v).minor = 0
bumpMajorResetsMinor (MkSemVer _ _ _ _ _) = Refl

||| bumpMajor resets patch to 0.
public export
bumpMajorResetsPatch : (v : SemVer) -> (bumpMajor v).patch = 0
bumpMajorResetsPatch (MkSemVer _ _ _ _ _) = Refl

||| bumpMinor resets patch to 0.
public export
bumpMinorResetsPatch : (v : SemVer) -> (bumpMinor v).patch = 0
bumpMinorResetsPatch (MkSemVer _ _ _ _ _) = Refl

||| bumpMajor increments major.
public export
bumpMajorIncrements : (v : SemVer) -> (bumpMajor v).major = S v.major
bumpMajorIncrements (MkSemVer _ _ _ _ _) = Refl

||| bumpMinor increments minor.
public export
bumpMinorIncrements : (v : SemVer) -> (bumpMinor v).minor = S v.minor
bumpMinorIncrements (MkSemVer _ _ _ _ _) = Refl

||| bumpPatch increments patch.
public export
bumpPatchIncrements : (v : SemVer) -> (bumpPatch v).patch = S v.patch
bumpPatchIncrements (MkSemVer _ _ _ _ _) = Refl

||| bumpMajor preserves major field identity after decrement:
||| S of the original is the new major.
public export
bumpMajorPreservesMajor : (v : SemVer) -> (bumpMajor v).major = S v.major
bumpMajorPreservesMajor (MkSemVer _ _ _ _ _) = Refl

--------------------------------------------------------------------------------
-- Stability Properties
--------------------------------------------------------------------------------

||| 0.x.y versions are never stable (major must be >= 1).
public export
zeroMajorNotStable : (v : SemVer) -> v.major = 0 -> isStable v = False
zeroMajorNotStable v prf = rewrite prf in Refl

||| After bumpMajor from 0.x.y, the version has major >= 1.
||| S 0 = 1, so (bumpMajor v).major >= 1.
public export
bumpFromZeroGivesOne : (v : SemVer) -> v.major = 0 -> (bumpMajor v).major = 1
bumpFromZeroGivesOne (MkSemVer _ _ _ _ _) prf = cong S prf

||| Bumped versions are not prereleases (prerelease list is cleared).
public export
bumpMajorNotPrerelease : (v : SemVer) -> isPrerelease (bumpMajor v) = False
bumpMajorNotPrerelease (MkSemVer _ _ _ _ _) = Refl

public export
bumpMinorNotPrerelease : (v : SemVer) -> isPrerelease (bumpMinor v) = False
bumpMinorNotPrerelease (MkSemVer _ _ _ _ _) = Refl

public export
bumpPatchNotPrerelease : (v : SemVer) -> isPrerelease (bumpPatch v) = False
bumpPatchNotPrerelease (MkSemVer _ _ _ _ _) = Refl

--------------------------------------------------------------------------------
-- Prerelease Identifier Ordering Properties
--------------------------------------------------------------------------------

||| Numeric identifiers sort before alphanumeric (SemVer spec section 11.4.1).
public export
numericBeforeAlpha : (n : Nat) -> (s : String) -> compare (NumericId n) (AlphaId s) = LT
numericBeforeAlpha _ _ = Refl

||| Alphanumeric identifiers sort after numeric.
public export
alphaAfterNumeric : (s : String) -> (n : Nat) -> compare (AlphaId s) (NumericId n) = GT
alphaAfterNumeric _ _ = Refl

--------------------------------------------------------------------------------
-- Compatibility Properties
--------------------------------------------------------------------------------

||| Every number equals itself.
equalsSelf : (n : Nat) -> (n == n) = True
equalsSelf 0 = Refl
equalsSelf (S n) = equalsSelf n

||| Three tests that hold, hold together.
allThree : (a, b, c : Bool) -> a = True -> b = True -> c = True -> (a && (b && c)) = True
allThree _ _ _ Refl Refl Refl = Refl

||| A stable version is compatible with itself.
public export
compatibleWithSelf : (v : SemVer) -> isStable v = True -> isCompatible v v = True
compatibleWithSelf v stable =
  allThree (v.major == v.major) (isStable v) (isStable v) (equalsSelf v.major) stable stable

||| OWED: `satisfiesGTE` is reflexive — every version satisfies `>=`
||| itself. By definition `satisfiesGTE v v = compare v v /= LT`, so
||| the claim reduces to showing `compare v v = EQ`. Held back by
||| Idris2 0.8.0 not reducing the four nested case-splits of the
||| `Ord SemVer` instance (`compare a.major b.major`, `a.minor`,
||| `a.patch`, then `comparePre a.prerelease b.prerelease`) to `EQ`
||| by Refl alone for an abstract `v : SemVer` — each branch needs a
||| `compareNatRefl : (n : Nat) -> compare n n = EQ` lemma plus a
||| list-induction lemma for the local `comparePre`. Discharge once
||| an `Ord`-reflexivity lemma is available for `Nat` and `List` is
||| chained through `comparePre`.
public export
0 satisfiesGTERefl : (v : SemVer) -> satisfiesGTE v v = True

||| A number compares equal to itself.
compareNatSelf : (n : Nat) -> compare n n = EQ
compareNatSelf 0 = Refl
compareNatSelf (S n) = compareNatSelf n

||| The part of `satisfiesGTERefl` that can be proved: a release version,
||| one with no prerelease tags, satisfies `>=` itself. The statement above
||| also covers prerelease tags. Text tags are compared by a primitive that
||| Idris2 does not compute on a variable, and the tag-list comparison is
||| local to the `Ord SemVer` instance, so a proof file cannot name it.
public export
satisfiesGTEReflRelease : (major, minor, patch : Nat) -> (build : List String) ->
                          satisfiesGTE (MkSemVer major minor patch [] build)
                                       (MkSemVer major minor patch [] build) = True
satisfiesGTEReflRelease major minor patch build =
  rewrite compareNatSelf major in
  rewrite compareNatSelf minor in
  rewrite compareNatSelf patch in Refl

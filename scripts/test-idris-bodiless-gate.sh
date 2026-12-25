#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# Negative and positive controls for check-idris-bodiless.sh: the current tree
# passes, a planted bodiless lemma fails, a stale ledger row fails, and each
# layout hazard the detector must handle is classified correctly.
set -euo pipefail
here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
repo=$(cd "$here/.." && pwd)
gate="$here/check-idris-bodiless.sh"
detector="$here/idris-bodiless.awk"
work=$(mktemp -d -t proven-bodiless-controls.XXXXXXXX)
trap 'rm -rf -- "$work"' EXIT
pass=0

expect_pass() {  # label, dir, src, ledger (paths relative to dir)
  local label=$1 dir=$2 src=$3 ledger=$4
  if ! (cd "$dir" && bash "$gate" "$src" "$ledger") > "$work/stdout" 2> "$work/stderr"; then
    printf 'FAIL: expected gate success for %s\n' "$label" >&2; cat "$work/stdout" "$work/stderr" >&2; exit 1
  fi
  pass=$((pass + 1))
}
expect_fail() {  # label, dir, src, ledger, required stderr text
  local label=$1 dir=$2 src=$3 ledger=$4 want=$5 rc=0
  (cd "$dir" && bash "$gate" "$src" "$ledger") > "$work/stdout" 2> "$work/stderr" || rc=$?
  if (( rc != 1 )); then
    printf 'FAIL: gate exit %d (want 1) for %s\n' "$rc" "$label" >&2; cat "$work/stdout" "$work/stderr" >&2; exit 1
  fi
  grep -qF -- "$want" "$work/stderr" || {
    printf 'FAIL: wrong failure mechanism for %s (wanted: %s)\n' "$label" "$want" >&2; cat "$work/stderr" >&2; exit 1
  }
  pass=$((pass + 1))
}
header() { printf '# control ledger\nfile\tscope\tname\tquantity\tstatus\n'; }

# 1. The current tree passes against the checked-in ledger.
expect_pass 'current tree and checked-in ledger' "$repo" src verification/bodiless-ledger.tsv

# 2. A copy of the tree with one new bodiless lemma fails, naming it.
mkdir -p "$work/tree"
cp -R "$repo/src" "$work/tree/src"
cp "$repo/verification/bodiless-ledger.tsv" "$work/tree/ledger.tsv"
target="$work/tree/src/Proven/Core.idr"
printf '\npublic export\n0 plantedFalse : (n : Nat) -> n = S n\n' >> "$target"
expect_fail 'planted bodiless lemma in the real tree' "$work/tree" src ledger.tsv \
  'unrecorded bodiless declaration (erased) at'
grep -qF 'plantedFalse' "$work/stderr" || { echo 'FAIL: planted lemma not named' >&2; exit 1; }
cp "$repo/src/Proven/Core.idr" "$target"

# 3. A stale ledger row (no such bodiless declaration) fails.
{ cat "$repo/verification/bodiless-ledger.tsv"; printf 'src/Proven/Core.idr\t-\tnoSuchLemma\terased\towed\n'; } > "$work/tree/ledger.tsv"
expect_fail 'stale ledger row' "$work/tree" src ledger.tsv 'stale ledger row: src/'

# 4. Giving a recorded declaration a body without deleting its row fails.
# Read the ledger once, then pick a row: piping grep into an awk that exits
# early can kill grep with SIGPIPE, which pipefail turns into a failure.
ledger_rows=$(grep -v '^#' "$repo/verification/bodiless-ledger.tsv")
row=$(awk -F'\t' 'NR > 1 && $2 == "-" && $4 == "erased" { print; exit }' <<< "$ledger_rows")
IFS=$'\t' read -r rfile _ rname _ _ <<< "$row"
cp "$repo/verification/bodiless-ledger.tsv" "$work/tree/ledger.tsv"
# Replace the signature with a defined one (a body that is itself bodiless-free).
awk -v n="$rname" '
  !done && match($0, "^(public export |export |private )?0 " n "[[:space:]]*:") { print "0 " n " : Unit"; print n " = ()"; skip = 1; done = 1; next }
  skip && /^[[:space:]]+/ { next }
  { skip = 0; print }
' "$repo/$rfile" > "$work/tree/$rfile"
expect_fail "fixed declaration $rname left in the ledger" "$work/tree" src ledger.tsv 'stale ledger row'
cp "$repo/$rfile" "$work/tree/$rfile"

# 5. Ledger hygiene: status other than owed, bad header, duplicate row.
sed 's/\towed$/\tadmitted/' "$repo/verification/bodiless-ledger.tsv" > "$work/tree/ledger.tsv"
expect_fail 'status other than owed' "$work/tree" src ledger.tsv 'status must be owed'
sed 's/^file\tscope/files\tscope/' "$repo/verification/bodiless-ledger.tsv" > "$work/tree/ledger.tsv"
expect_fail 'bad ledger header' "$work/tree" src ledger.tsv 'bad header'
{ cat "$repo/verification/bodiless-ledger.tsv"; grep -v '^#' "$repo/verification/bodiless-ledger.tsv" | sed -n 2p; } > "$work/tree/ledger.tsv"
expect_fail 'duplicate ledger row' "$work/tree" src ledger.tsv 'duplicate row'
rc=0; (cd "$work/tree" && bash "$gate" src missing.tsv) >/dev/null 2>&1 || rc=$?
(( rc == 2 )) || { echo "FAIL: missing ledger gave exit $rc, want 2 (NOT RUN)" >&2; exit 1; }
pass=$((pass + 1))
printf 'Prose.\n\n> x : Nat\n' > "$work/tree/src/Lit.lidr"
rc=0; (cd "$work/tree" && bash "$gate" src ledger.tsv) >/dev/null 2>"$work/stderr" || rc=$?
(( rc == 2 )) && grep -qF 'literate Idris' "$work/stderr" || { echo "FAIL: a .lidr source gave exit $rc, want 2 (NOT RUN)" >&2; exit 1; }
rm -f "$work/tree/src/Lit.lidr"
pass=$((pass + 1))

# 6. Layout hazards, checked against the detector's verdict for each name.
mkdir -p "$work/hz/src"
cat > "$work/hz/src/Hazard.idr" <<'IDR'
module Hazard
%default total

||| doc comment: fakeDoc : Nat
-- line comment: fakeLine : Nat
{- block comment
   fakeBlock : Nat
-}
str : String
str = "fakeStr : Nat"

public export
0 erasedHole : (n : Nat) -> n = S n

export
runtimeHole : Nat -> Nat

linearHole : (1 x : Nat) -> Nat
-- with a 1 quantity
1 linHole : Nat

public export
defined : Nat -> Nat
defined Z = Z
defined (S k) = defined k

%foreign "C:abs,libc"
prim__abs : Int -> Int

%foreign "C:labs,libc"
         "javascript:lambda:x=>x"
prim__labs : Int -> Int

-- %foreign "C:commented,libc"
prim__commented : Int -> Int

(>>>) : Nat -> Nat -> Nat
(<+>) : Nat -> Nat -> Nat
x <+> y = x + y
plus2 : Nat -> Nat -> Nat
a `plus2` b = a + b
export infixl 5 <->
export infixr 6 <=>
-- An infix clause defines its operator, never its left operand.
leftOp : Nat
(<->) : Nat -> Nat -> Nat
leftOp <-> y = y
-- A fixity declaration names an operator without defining it.
(<=>) : Nat -> Nat -> Nat

Alias : Type
Alias = String
Postulated : Type

namespace Inner
  export
  innerHole : Nat
  export
  innerDef : Nat
  innerDef = 0

mutual
  isEven : Nat -> Bool
  isEven Z = True
  isEven (S k) = isOdd k
  isOdd : Nat -> Bool

laterDef : Nat
laterDef = 3

public export
interface Shape a where
  area : a -> Nat
  perim : a -> Nat
  perim _ = 0

record Point where
  constructor MkPoint
  px : Nat
  py, pz : Nat

data Vec : Nat -> Type where
  Nil : Vec Z
  (::) : Nat -> Vec n -> Vec (S n)

Shape Nat where
  area n = n

useWhere : Nat -> Nat
useWhere x = helper x
  where
    helper : Nat -> Nat
    helper y = y
    localHole : Nat

infixWhere : Nat -> Nat
infixWhere n = n `combine` n
  where
    x : Nat
    combine : Nat -> Nat -> Nat
    x `combine` y = y

withClause : Nat -> Nat
withClause n with (n)
  withClause n | Z = Z
  withClause n | S k = k
IDR
awk -f "$detector" "$work/hz/src/Hazard.idr" | awk -F'\t' '{ print $3 "\t" $4 "\t" $5 "\t" $6 }' > "$work/hz/got.tsv"
cat > "$work/hz/want.tsv" <<'TSV'
-	str	runtime	defined
-	erasedHole	erased	bodiless
-	runtimeHole	runtime	bodiless
-	linearHole	runtime	bodiless
-	linHole	linear	bodiless
-	defined	runtime	defined
-	prim__abs	runtime	foreign
-	prim__labs	runtime	foreign
-	prim__commented	runtime	bodiless
-	>>>	runtime	bodiless
-	<+>	runtime	defined
-	plus2	runtime	defined
-	leftOp	runtime	bodiless
-	<->	runtime	defined
-	<=>	runtime	bodiless
-	Alias	runtime	defined
-	Postulated	runtime	bodiless
Inner	innerHole	runtime	bodiless
Inner	innerDef	runtime	defined
-	isEven	runtime	defined
-	isOdd	runtime	bodiless
-	laterDef	runtime	defined
interface	area	runtime	member
interface	perim	runtime	member
record	px	runtime	member
record	py	runtime	member
record	pz	runtime	member
data	Nil	runtime	member
data	::	runtime	member
-	useWhere	runtime	defined
useWhere.where	helper	runtime	defined
useWhere.where	localHole	runtime	bodiless
-	infixWhere	runtime	defined
infixWhere.where	x	runtime	bodiless
infixWhere.where	combine	runtime	defined
-	withClause	runtime	defined
TSV
if ! diff -u "$work/hz/want.tsv" "$work/hz/got.tsv" >&2; then
  echo 'FAIL: detector misclassified a layout hazard (diff: want -> got)' >&2; exit 1
fi
pass=$((pass + 1))
# The hazard module type-checks in Idris2 when it is available, so the
# controls describe Idris2 code, not a lexer fiction.
if command -v idris2 >/dev/null; then
  (cd "$work/hz/src" && idris2 --no-banner --check Hazard.idr > "$work/hz/check.log" 2>&1) || {
    echo 'FAIL: the hazard fixture does not type-check' >&2; cat "$work/hz/check.log" >&2; exit 1
  }
  pass=$((pass + 1))
  # 7. The Idris2 cross-check agrees with the detector on the fixture, and
  #    catches a detector that calls every bodiless declaration defined.
  printf 'package hz\nsourcedir = "src"\nmodules = Hazard\n' > "$work/hz/hz.ipkg"
  mkdir -p "$work/bin"
  cp "$here/crosscheck-idris-bodiless.sh" "$detector" "$work/bin/"
  if ! bash "$work/bin/crosscheck-idris-bodiless.sh" "$work/hz/hz.ipkg" "$work/hz/xc" > "$work/stdout" 2> "$work/stderr"; then
    echo 'FAIL: Idris2 cross-check disagrees with the detector on the hazard fixture' >&2
    cat "$work/stdout" "$work/stderr" >&2; exit 1
  fi
  grep -q 'confirmed bodiless by Idris2' "$work/stdout" || { echo 'FAIL: cross-check printed no summary' >&2; exit 1; }
  pass=$((pass + 1))
  sed -i 's/else verdict = "bodiless"/else verdict = "defined"/' "$work/bin/idris-bodiless.awk"
  rm -rf "$work/hz/xc" "$work/hz/build"
  rc=0
  bash "$work/bin/crosscheck-idris-bodiless.sh" "$work/hz/hz.ipkg" "$work/hz/xc" > "$work/stdout" 2> "$work/stderr" || rc=$?
  if (( rc != 1 )) || ! grep -q 'erasedHole: detector says defined, Idris2 says no clauses' "$work/stderr"; then
    echo "FAIL: cross-check accepted a detector blind to bodiless declarations (exit $rc)" >&2
    cat "$work/stdout" "$work/stderr" >&2; exit 1
  fi
  pass=$((pass + 1))
else
  echo 'NOTE: idris2 not on PATH; the Idris2 controls (fixture type-check, cross-check) were NOT RUN' >&2
fi
printf 'PASS: %d bodiless gate controls (current tree passes; planted lemma, stale row, ledger faults and layout hazards caught)\n' "$pass"

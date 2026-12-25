#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# Proof-honesty gate: fail on any bodiless Idris2 declaration that is not
# recorded in the ledger, and on any ledger row that no longer matches one.
#
#   check-idris-bodiless.sh [SOURCE_ROOT] [LEDGER]
#
# Idris2 0.8.0 accepts a type signature with no definition and reports it
# total ("All cases covered"), even under %default total and --total. Each
# such declaration is in effect a postulate, invisible to the totality checker
# and to the believe_me gate. A two-line module proves Z = S Z this way:
#
#   0 falseLemma : (n : Nat) -> n = S n
#   0 useErased : Z = S Z
#   useErased = falseLemma Z
#
# The ledger lists every current one, each marked `owed`. The list may only
# shrink: give a declaration a body (or delete it) and delete its row in the
# same change. Admitting one as a trusted-base axiom is an owner decision
# under standards docs/TRUSTED-BASE-REDUCTION-POLICY.adoc, not a ledger edit;
# this gate accepts no other status.
#
# Detection is lexical (scripts/idris-bodiless.awk). In CI,
# scripts/crosscheck-idris-bodiless.sh asks Idris2 itself (:di) about every
# signature in the modules proven.ipkg builds, and fails if Idris and the
# lexer disagree. A pass here discharges no proof.
# Exit 0 PASS, 1 FAIL, 2 NOT RUN (missing input).
set -euo pipefail
unset CDPATH
here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
source_root=${1:-src}
ledger=${2:-verification/bodiless-ledger.tsv}
detector="$here/idris-bodiless.awk"

[[ -d $source_root ]] || { echo "NOT RUN: Idris source root not found: $source_root" >&2; exit 2; }
[[ -s $ledger ]] || { echo "NOT RUN: missing or empty ledger: $ledger" >&2; exit 2; }
[[ -s $detector ]] || { echo "NOT RUN: missing detector: $detector" >&2; exit 2; }

mapfile -d '' -t dangling < <(find -L "$source_root" -type l -print0)
if (( ${#dangling[@]} > 0 )); then
  echo "NOT RUN: dangling symlink under $source_root: ${dangling[0]}" >&2; exit 2
fi
# Follow symlinks so a linked source is scanned, but scan each real file once
# (src/abi links to src/Proven/FFI): the first path in C sort order is kept.
mapfile -d '' -t sources < <(find -L "$source_root" -type f -name '*.idr' -print0 | LC_ALL=C sort -z \
  | while IFS= read -r -d '' f; do printf '%s\t%s\0' "$(realpath -e -- "$f")" "$f"; done \
  | awk -v RS='\0' -v ORS='\0' -F'\t' '!seen[$1]++ { print $2 }')
(( ${#sources[@]} > 0 )) || { echo "NOT RUN: no Idris2 sources under $source_root" >&2; exit 2; }
# Capture, then test: under pipefail, `find | grep -q` can report a match as
# a miss when grep exits early and find dies of SIGPIPE.
literate=$(find -L "$source_root" -type f -name '*.lidr' -print)
if [[ -n $literate ]]; then
  echo "NOT RUN: literate Idris (.lidr) under $source_root is not supported by the detector" >&2; exit 2
fi

work=$(mktemp -d -t proven-bodiless.XXXXXXXX)
trap 'rm -rf -- "$work"' EXIT
fail=0
bad() { echo "FAIL: $*" >&2; fail=1; }

# Detector rows: file line scope name quantity verdict queryable.
if ! awk -f "$detector" "${sources[@]}" > "$work/rows.tsv"; then
  echo "NOT RUN: detector failed (unterminated comment or string?)" >&2; exit 2
fi
awk -F'\t' -v OFS='\t' '$6 == "bodiless" { print $1, $3, $4, $5, $2 }' "$work/rows.tsv" \
  | LC_ALL=C sort > "$work/found.tsv"

# Ledger rows: file scope name quantity status. '#' lines are comments; the
# first other line must be the column header.
awk -F'\t' -v OFS='\t' -v L="$ledger" '
  /^#/ { next }
  !hdr { hdr = 1
         if ($0 != "file\tscope\tname\tquantity\tstatus") { printf "FAIL: %s: bad header: %s\n", L, $0 > "/dev/stderr"; bad = 1 }
         next }
  NF != 5 { printf "FAIL: %s:%d: expected 5 tab-separated fields, got %d\n", L, NR, NF > "/dev/stderr"; bad = 1; next }
  $4 !~ /^(erased|linear|runtime)$/ { printf "FAIL: %s:%d: bad quantity %s\n", L, NR, $4 > "/dev/stderr"; bad = 1; next }
  $5 != "owed" { printf "FAIL: %s:%d: status must be owed (admission is an owner decision), got %s\n", L, NR, $5 > "/dev/stderr"; bad = 1; next }
  { key = $1 OFS $2 OFS $3 OFS $4
    if (key in seen) { printf "FAIL: %s:%d: duplicate row %s\n", L, NR, key > "/dev/stderr"; bad = 1; next }
    seen[key] = 1; print key }
  END { if (!hdr) { printf "FAIL: %s: no header row\n", L > "/dev/stderr"; bad = 1 }
        exit bad }
' "$ledger" | LC_ALL=C sort > "$work/ledger.tsv" || fail=1

cut -f1-4 "$work/found.tsv" > "$work/found.keys"
while IFS=$'\t' read -r file scope name qty line; do
  bad "unrecorded bodiless declaration ($qty) at $file:$line: $name (scope $scope); give it a body"
done < <(LC_ALL=C comm -23 "$work/found.keys" "$work/ledger.tsv" \
         | awk -F'\t' -v OFS='\t' 'NR == FNR { new[$0] = 1; next }
             (($1 OFS $2 OFS $3 OFS $4) in new) { print }' - "$work/found.tsv")
while IFS=$'\t' read -r file scope name qty; do
  bad "stale ledger row: $file $scope $name $qty matches no bodiless declaration; delete the row"
done < <(LC_ALL=C comm -13 "$work/found.keys" "$work/ledger.tsv")

total=$(wc -l < "$work/found.tsv")
erased=$(awk -F'\t' '$4 == "erased"' "$work/found.tsv" | wc -l)
linear=$(awk -F'\t' '$4 == "linear"' "$work/found.tsv" | wc -l)
runtime=$(awk -F'\t' '$4 == "runtime"' "$work/found.tsv" | wc -l)
nfiles=$(cut -f1 "$work/found.tsv" | sort -u | wc -l)
rows=$(wc -l < "$work/ledger.tsv")
printf 'bodiless declarations: %d (%d erased, %d linear, %d runtime) in %d files; ledger rows: %d; scanned %d files\n' \
  "$total" "$erased" "$linear" "$runtime" "$nfiles" "$rows" "${#sources[@]}"
if (( fail )); then
  echo "FAIL: bodiless declarations and $ledger disagree" >&2
  exit 1
fi
echo "PASS: every bodiless declaration is recorded as owed; none of them is a proof"

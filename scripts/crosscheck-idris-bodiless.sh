#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# Ask Idris2 itself whether the lexical bodiless detector is right.
#
#   crosscheck-idris-bodiless.sh [IPKG] [OUT_DIR]
#
# For every module IPKG lists or its build compiled (a .ttc under the build
# directory with a source under sourcedir), load it in the Idris2 REPL
# (with the settings IPKG declares) and ask about each module- or namespace-level signature the detector
# (scripts/idris-bodiless.awk) found: :printdef where the detector saw clauses
# (Idris must list some), :di where it saw none. :di prints "undefined" for a
# declaration with no definition and "Foreign definition" for %foreign.
# Fails when:
#   * a listed module does not load;
#   * Idris and the detector disagree about a signature (bodiless, defined
#     or foreign), or Idris does not know a name the detector found;
#   * :browse lists an exported lower-case name or operator the detector did
#     not see, and :di says it is undefined (a declaration the lexer missed).
# Not covered: modules the package does not build (the lexical gate still
# scans them), local where/let signatures (the REPL cannot name them), and
# upper-case names that :browse lists but the lexer did not see as signatures.
#
# Run it after `idris2 --build IPKG`; loading may rewrite TTC files under the
# package build directory. Exit 0 PASS, 1 FAIL, 2 NOT RUN.
set -euo pipefail
unset CDPATH
here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
ipkg=${1:-proven.ipkg}
out=${2:-build/bodiless-crosscheck}
detector="$here/idris-bodiless.awk"
command -v idris2 >/dev/null || { echo "NOT RUN: idris2 not on PATH" >&2; exit 2; }
[[ -s $ipkg ]] || { echo "NOT RUN: missing package file: $ipkg" >&2; exit 2; }
root=$(cd "$(dirname "$ipkg")" && pwd)
srcdir=$(sed -n 's/^sourcedir[[:space:]]*=[[:space:]]*"\(.*\)"[[:space:]]*$/\1/p' "$ipkg")
srcdir=${srcdir:-.}
mkdir -p "$out"
# The REPL is given IPKG's settings explicitly. --find-ipkg takes the first
# .ipkg that listDir returns for the current directory (Idris2 0.8.0,
# Core/Directory.idr, findIpkgFile), and this repository keeps several at its
# root (core-only, test-simple, test-ffi, proven-ffi, ...), so which one it
# reads depends on the filesystem. CI on 9fe07c8 read one without contrib or
# this build directory, rebuilt modules and failed on
# `Module Data.Nat.Division not found`. The flags are read with
# `idris2 --dump-ipkg-json`, so IPKG stays their only source.
command -v jq >/dev/null || { echo "NOT RUN: jq not on PATH" >&2; exit 2; }
pkgjson=$(cd "$root" && idris2 --dump-ipkg-json "$(basename "$ipkg")") \
  || { echo "NOT RUN: idris2 could not read $ipkg" >&2; exit 2; }
mapfile -t replflags < <(jq -r '
  "--source-dir", (.sourcedir // "."), "--build-dir", (.builddir // "build"),
  (.depends // [] | .[] | keys[0] | select(. != "base" and . != "prelude") | ("-p", .))
' <<<"$pkgjson")
read -r -a pkgopts <<<"$(jq -r '.opts // ""' <<<"$pkgjson")"
repl() { local file=$1; (cd "$root" && idris2 --no-banner "${replflags[@]}" "${pkgopts[@]}" "$file"); }
fail=0
bad() { echo "FAIL: $*" >&2; fail=1; }

# Module names from the `modules =` field (comments stripped).
awk '
  /^modules[[:space:]]*=/ { on = 1; sub(/^modules[[:space:]]*=/, "") }
  on && /^[a-z][a-z_]*[[:space:]]*=/ { on = 0 }
  on { sub(/--.*/, ""); gsub(/,/, " "); for (i = 1; i <= NF; i++) print $i }
' "$ipkg" > "$out/modules.txt"
[[ -s $out/modules.txt ]] || { echo "NOT RUN: no modules listed in $ipkg" >&2; exit 2; }
# Add every module the package build compiled as a dependency without listing
# it (a .ttc under the build directory whose source is under sourcedir).
builddir=$(sed -n 's/^builddir[[:space:]]*=[[:space:]]*"\(.*\)"[[:space:]]*$/\1/p' "$ipkg")
builddir=${builddir:-build}
if [[ -d $root/$builddir/ttc ]]; then
  (cd "$root/$builddir/ttc" && find . -name '*.ttc' | sed 's#^\./[^/]*/##; s#\.ttc$##') \
    | while IFS= read -r p; do [[ -f $root/$srcdir/$p.idr ]] && printf '%s\n' "${p//\//.}"; done >> "$out/modules.txt"
fi
LC_ALL=C sort -u -o "$out/modules.txt" "$out/modules.txt"

modules=0 queried=0 browsed=0 agree_bodiless=0
while IFS= read -r mod; do
  rel="${mod//.//}.idr"
  file="$srcdir/$rel"
  [[ -f $root/$file ]] || { bad "$ipkg lists $mod but $file is missing"; continue; }
  modules=$((modules + 1))
  tag="$out/${mod}"
  # Detector rows for this file, and the commands to run.
  (cd "$root" && awk -f "$detector" "$file") > "$tag.rows"
  awk -F'\t' -v M="$mod" '
    function q(n) { return (n ~ /^[A-Za-z_][A-Za-z0-9_'"'"']*$/) ? n : "(" n ")" }
    BEGIN { print ":browse " M }
    $7 == "yes" && $3 != "-" && !($3 in ns) { ns[$3] = 1; s = $3; gsub(/\//, ".", s); print ":browse " M "." s }
    # :printdef is cheap and lists clauses; :di can take minutes on a large
    # case tree, so it is kept for the declarations the detector says have none.
    $7 == "yes" { s = ($3 == "-") ? "" : $3 "."; gsub(/\//, ".", s)
                 print (($6 == "defined") ? ":printdef " : ":di ") M "." s q($4) }
    END { print ":q" }
  ' "$tag.rows" > "$tag.cmd"
  repl "$file" < "$tag.cmd" > "$tag.out" 2>&1 || true
  # Split the transcript at each "<module>> " prompt: response i answers command i.
  awk -v P="$mod> " -v C="$tag.cmd" -v R="$tag.rows" -v F="$file" '
    BEGIN {
      while ((getline l < C) > 0) cmd[++nc] = l
      while ((getline l < R) > 0) { split(l, f, "\t"); if (f[7] == "yes") { want[++nw] = f[6]; wline[nw] = f[2]; wname[nw] = f[4] }; known[f[4]] = 1 }
      FS = "\n"
    }
    {
      line = $0
      while (index(line, P) == 1) { r++; line = substr(line, length(P) + 1) }
      if (r == 0) { if (line ~ /^Error:/ || line ~ /^Uncaught error:/) loaderr = 1; next }
      body[r] = (r in body) ? body[r] "\n" line : line
    }
    END {
      if (loaderr || r < nc) { printf "LOADFAIL\t%s\n", F; exit }
      w = 0
      for (i = 1; i <= nc; i++) {
        c = cmd[i]; n = split(body[i], b, "\n")
        if (c ~ /^:browse /) {
          for (j = 1; j <= n; j++) if (match(b[j], /^(0 |1 )?(\.?[a-z_][A-Za-z0-9_'"'"']*|\([^ ]+\)) : /)) {
            nm = b[j]; sub(/^(0 |1 )/, "", nm); sub(/ : .*/, "", nm); sub(/^\./, "", nm)
            if (nm ~ /^\(/) nm = substr(nm, 2, length(nm) - 2)
            if (!(nm in known) && !(nm in extra)) { extra[nm] = 1; printf "EXTRA\t%s\n", nm }
          }
          continue
        }
        if (c ~ /^:printdef /) {
          w++; got = "defined"
          if (b[1] ~ /^Error:/ || b[1] == "") got = "notfound"
          else if (b[1] ~ / is not a pattern matching definition$/) got = "no clauses"
          printf "DI\t%s\t%s\t%s\t%s\t%s\n", F, wline[w], wname[w], want[w], got
        }
        if (c ~ /^:di /) {
          w++; got = "notfound"
          if (n >= 2 && b[1] != "") got = (b[2] == "undefined") ? "bodiless" : (b[2] ~ /^Foreign definition/) ? "foreign" : "defined"
          printf "DI\t%s\t%s\t%s\t%s\t%s\n", F, wline[w], wname[w], want[w], got
        }
      }
    }
  ' "$tag.out" > "$tag.verdicts"
  if grep -q '^LOADFAIL' "$tag.verdicts"; then
    bad "$mod did not load in the Idris2 REPL (see $tag.out)"
    # Show the evidence in the log too: the transcript before the first
    # prompt, every error line, and how many responses came back.
    printf '  commands: %d; prompts seen: %d\n' "$(wc -l < "$tag.cmd")" "$(grep -o "$mod> " "$tag.out" | wc -l)" >&2
    { awk -v P="$mod> " 'index($0, P) == 1 { exit } { print }' "$tag.out" | head -n 20
      grep -nE '^(Error|Uncaught error):|^[[:space:]]*[0-9]+ \| ' "$tag.out" | head -n 20
      tail -n 5 "$tag.out"; } | sed 's/^/  | /' >&2
    continue
  fi
  while IFS=$'\t' read -r _ f l n lex idr; do
    queried=$((queried + 1))
    if [[ $lex != "$idr" ]]; then bad "$f:$l: $n: detector says $lex, Idris2 says $idr"
    elif [[ $lex == bodiless ]]; then agree_bodiless=$((agree_bodiless + 1)); fi
  done < <(grep '^DI' "$tag.verdicts")
  # Names :browse exported that the detector never saw: ask Idris about each.
  mapfile -t extra < <(awk -F'\t' '$1 == "EXTRA" { print $2 }' "$tag.verdicts")
  if (( ${#extra[@]} > 0 )); then
    browsed=$((browsed + ${#extra[@]}))
    nss=$(awk -F'\t' '$3 != "-" && $7 == "yes" { s = $3; gsub(/\//, ".", s); print s }' "$tag.rows" | sort -u)
    {
      for n in "${extra[@]}"; do
        [[ $n =~ ^[A-Za-z_][A-Za-z0-9_\']*$ ]] || n="($n)"
        echo ":di $mod.$n"
        for s in $nss; do echo ":di $mod.$s.$n"; done
      done
      echo ":q"
    } > "$tag.extra.cmd"
    repl "$file" < "$tag.extra.cmd" > "$tag.extra.out" 2>&1 || true
    awk -v P="$mod> " '
      { line = $0; while (index(line, P) == 1) { r++; n = 0; line = substr(line, length(P) + 1) }
        if (r == 0) next
        n++; if (n == 1) name = line; else if (n == 2 && line == "undefined") print "MISSED\t" name }
    ' "$tag.extra.out" > "$tag.missed"
    while IFS=$'\t' read -r _ n; do bad "$file: Idris2 reports $n undefined but the detector did not see its signature"; done < "$tag.missed"
  fi
done < "$out/modules.txt"

printf 'crosscheck: %d modules loaded; %d signatures asked (:printdef or :di); %d confirmed bodiless by Idris2; %d :browse names the detector did not list asked with :di\n' \
  "$modules" "$queried" "$agree_bodiless" "$browsed"
if (( fail )); then echo "FAIL: Idris2 and the bodiless detector disagree" >&2; exit 1; fi
echo "PASS: Idris2 agrees with the bodiless detector on every module in $ipkg"

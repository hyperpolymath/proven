#!/usr/bin/env bash
# Is every .idr file under src accounted for?
#
#   check-src-coverage.sh              compare the files, then compile the listed ones
#   check-src-coverage.sh --names      compare the files only (needs no compiler)
#   check-src-coverage.sh --self-test  plant each fault and see it refused
#
# A file is accounted for if proven.ipkg builds it or src/NOT-BUILT lists it.
# A listed file must still match its state there (alone or broken), so a
# repaired file cannot stay on the list and a broken one cannot pass as built.
#
# Exit: 0 all accounted for; 1 a fault, named on stderr; 2 the check could not run.
set -euo pipefail

ROOT=${ROOT:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}
IDRIS2=${IDRIS2:-idris2}
LIMIT=${LIMIT:-300}

cannot_run() { echo "check-src-coverage: cannot run: $1" >&2; exit 2; }

# The modules proven.ipkg builds. Comments are not modules.
built_modules() {
  sed 's/--.*//' "$ROOT/proven.ipkg" |
    awk '/^modules[ \t]*=/ { on = 1; sub(/^modules[ \t]*=/, "") }
         on && /^[a-z]+[ \t]*=/ { on = 0 }
         on { gsub(/[ \t,]+/, "\n"); print }' | sed '/^$/d' | sort
}

# The answer for one module: alone, broken, or unanswered. `idris2 --check` exits 0
# when an import is missing, so the text is read as well as the exit code.
state_of() {
  local out rc=0
  out=$(cd "$ROOT/src" && timeout "$LIMIT" "$IDRIS2" --no-color --total -p contrib -p network \
        --check "${1//.//}.idr" 2>&1) || rc=$?
  if [[ "$rc" -eq 124 ]]; then echo "unanswered after $LIMIT seconds"
  elif [[ "$rc" -ne 0 ]] || grep -q '^Error' <<<"$out"; then echo broken
  else echo alone; fi
}

main() {
  local names_only=$1 bad=0 work m state reason got
  [[ -f "$ROOT/proven.ipkg" ]] || cannot_run "no proven.ipkg"
  [[ -f "$ROOT/src/NOT-BUILT" ]] || cannot_run "no src/NOT-BUILT"
  work=$(mktemp -d)
  # shellcheck disable=SC2064 # work is known now
  trap "rm -rf '$work'" RETURN
  fault() { echo "::error::$1" >&2; bad=1; }

  (cd "$ROOT/src" && find . -name '*.idr' -not -path './build/*') |
    sed 's#^\./##; s#\.idr$##; s#/#.#g' | sort > "$work/files"
  built_modules > "$work/built"
  sed '/^#/d; /^[[:space:]]*$/d' "$ROOT/src/NOT-BUILT" > "$work/list"
  cut -d'|' -f1 "$work/list" | sort > "$work/listed"
  [[ -s "$work/files" ]] || cannot_run "no .idr file under src"
  [[ -s "$work/built" ]] || cannot_run "no module read from proven.ipkg"

  while read -r m; do fault "$m is listed twice in src/NOT-BUILT"; done < <(uniq -d "$work/listed")
  while read -r m; do fault "$m is in proven.ipkg and in src/NOT-BUILT; take it out of one"
  done < <(comm -12 <(sort -u "$work/built") <(sort -u "$work/listed"))
  sort -u "$work/built" "$work/listed" > "$work/known"
  while read -r m; do fault "$m: nothing builds it and src/NOT-BUILT does not list it"
  done < <(comm -23 "$work/files" "$work/known")
  while read -r m; do fault "$m is named, but src has no such file"
  done < <(comm -13 "$work/files" "$work/known")

  while IFS='|' read -r m state reason; do
    case "$state" in alone|broken) ;; *) fault "$m: unknown state '$state'"; continue ;; esac
    [[ -n "$reason" ]] || fault "$m: no reason given"
    if [[ "$names_only" = yes ]] || [[ ! -f "$ROOT/src/${m//.//}.idr" ]]; then continue; fi
    got=$(state_of "$m")
    if [[ "$got" = "$state" ]]; then echo "ok    $m is $state"
    elif [[ "$got" = alone ]]; then fault "$m compiles now: take it off src/NOT-BUILT and add it to proven.ipkg"
    else fault "$m is listed as $state, but is $got"; fi
  done < "$work/list"

  echo "$(wc -l < "$work/files") files under src: $(sort -u "$work/built" | wc -l) built, $(wc -l < "$work/list") listed"
  return "$bad"
}

self_test() {
  local t fails=0
  t=$(mktemp -d)
  # shellcheck disable=SC2064
  trap "rm -rf '$t'" RETURN
  # A stand-in compiler: the first line of the file says how it answers.
  cat > "$t/idris2" <<'SH'
#!/usr/bin/env bash
case "$(head -1 "${!#}")" in
  *ERROR0*) echo "Error: Module X not found"; exit 0 ;;
  *ERROR*) echo "Error: no"; exit 1 ;;
  *SLOW*) sleep 5 ;;
esac
SH
  chmod +x "$t/idris2"
  fresh() {
    rm -rf "$t/r"; mkdir -p "$t/r/src/P"
    printf 'package p\nmodules = P\n  -- , P.Off  a comment\n  , P.A\n\ndepends = base\n' > "$t/r/proven.ipkg"
    for f in P P/A P/Prog; do echo '-- OK' > "$t/r/src/$f.idr"; done
    echo '-- ERROR' > "$t/r/src/P/Bad.idr"; echo '-- ERROR0' > "$t/r/src/P/Bad0.idr"
    printf '# note\n\nP.Prog|alone|program\nP.Bad|broken|why\nP.Bad0|broken|why\n' > "$t/r/src/NOT-BUILT"
  }
  expect() { # name, expected exit, text that must appear
    local name=$1 want=$2 text=$3 rc=0 out
    out=$(ROOT="$t/r" IDRIS2=${COMPILER:-$t/idris2} LIMIT=1 bash "${BASH_SOURCE[0]}" 2>&1) || rc=$?
    if [[ "$rc" -eq "$want" ]] && grep -qF -- "$text" <<<"$out"; then echo "ok    $name"
    else echo "FAIL  $name: exit $rc, wanted $want and '$text'"; echo "$out"; fails=1; fi
  }
  fresh; expect "everything accounted for" 0 "5 files under src: 2 built, 3 listed"
  fresh; echo '-- OK' > "$t/r/src/P/New.idr"; expect "a new file nobody builds" 1 "P.New: nothing builds it"
  fresh; echo '-- OK' > "$t/r/src/P/Off.idr"; expect "a module only named in a comment" 1 "P.Off: nothing builds it"
  fresh; echo '-- OK' > "$t/r/src/P/Bad.idr"; expect "a broken file that compiles now" 1 "P.Bad compiles now"
  fresh; echo '-- SLOW' > "$t/r/src/P/Bad.idr"; expect "a file with no answer in time" 1 "P.Bad is listed as broken, but is unanswered"
  fresh; echo '-- ERROR0' > "$t/r/src/P/Prog.idr"; expect "a program that broke, with exit 0" 1 "P.Prog is listed as alone, but is broken"
  fresh; rm "$t/r/src/P/Bad.idr"; expect "a listed file that is gone" 1 "P.Bad is named, but src has no such file"
  fresh; rm "$t/r/src/P/A.idr"; expect "a built file that is gone" 1 "P.A is named, but src has no such file"
  fresh; echo 'P.A|broken|why' >> "$t/r/src/NOT-BUILT"; expect "built and listed" 1 "P.A is in proven.ipkg and in src/NOT-BUILT"
  fresh; echo 'P.Bad|broken|why' >> "$t/r/src/NOT-BUILT"; expect "listed twice" 1 "P.Bad is listed twice"
  fresh; sed -i 's/P.Bad|broken|why/P.Bad|broken|/' "$t/r/src/NOT-BUILT"; expect "no reason" 1 "P.Bad: no reason given"
  fresh; sed -i 's/P.Bad|broken/P.Bad|fine/' "$t/r/src/NOT-BUILT"; expect "an unknown state" 1 "P.Bad: unknown state"
  fresh; rm "$t/r/src/NOT-BUILT"; expect "no list" 2 "cannot run"
  fresh; COMPILER=/no/such/idris2 expect "no compiler" 2 "cannot run"
  [[ "$fails" -eq 0 ]] && echo "self-test: 14 of 14 as expected"
}

case "${1:-}" in
  --self-test) self_test ;;
  --names) main yes ;;
  "") command -v "$IDRIS2" >/dev/null || cannot_run "$IDRIS2 not found"; main no ;;
  *) echo "usage: $(basename "$0") [--names|--self-test]" >&2; exit 2 ;;
esac

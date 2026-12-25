#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <jonathan.jewell@open.ac.uk>
# SMK (idris2 lane): the Idris FFI-export entry (test-simple.ipkg, src/Main.idr) builds with
# Idris 2 0.8.0, starts, and every value it prints matches the value it says it expects.
# The entry only prints "got (expected: want)"; this script is what asserts the pairs.
# Planted controls prove a mismatch, and output with no pairs, are failures rather than passes.
cd "$(dirname "${BASH_SOURCE[0]}")/.." || exit 2
. tests/kit/lib/ptb.sh
command -v idris2 >/dev/null || { echo "idris2-smoke: idris2 not found; absence is not a pass" >&2; exit 2; }

# Exit 0 when the text has at least one "<got> (expected: <want>)" line and every such line agrees.
pairs_agree() {
  local text=$1 n=0 got want line
  while IFS= read -r line; do
    [[ $line =~ :\ ([0-9-]+)\ \(expected:\ ([0-9-]+)\)$ ]] || continue
    got=${BASH_REMATCH[1]}; want=${BASH_REMATCH[2]}; n=$((n+1))
    [[ $got == "$want" ]] || { echo "idris2-smoke: mismatch: $line" >&2; return 1; }
  done <<< "$text"
  ((n > 0)) || { echo "idris2-smoke: no expected-value lines" >&2; return 1; }
}

ptb_ok SMK-idris2-build-ffi-entry idris2 --build test-simple.ipkg
bin=build-simple/exec/test_ffi_exports
out=$("$bin" 2>&1); rc=$?
ptb_eq SMK-idris2-ffi-entry-exit 0 "$rc"
ptb_ok SMK-idris2-ffi-entry-values-match pairs_agree "$out"
ptb_fails SMK-idris2-mismatch-is-not-a-pass pairs_agree $'  Shape equality (5, 5): 0 (expected: 1)'
ptb_fails SMK-idris2-no-pairs-is-not-a-pass pairs_agree 'nothing to compare'
ptb_fails SMK-idris2-missing-binary-is-not-a-pass tests/kit/lib/smoke.sh --expect x -- /nonexistent/binary
ptb_done

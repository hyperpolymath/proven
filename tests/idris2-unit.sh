#!/usr/bin/env bash
# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <jonathan.jewell@open.ac.uk>
# UT (idris2 lane): the proven library builds and installs with Idris 2 0.8.0, the
# property-test suite (tests.ipkg) builds against it, and its executable runs every module
# to the end. Each property module calls exitFailure on a failed check, so a non-zero exit
# is a failure. A planted Idris program that calls exitFailure proves this runner sees it.
cd "$(dirname "${BASH_SOURCE[0]}")/.." || exit 2
. tests/kit/lib/ptb.sh
command -v idris2 >/dev/null || { echo "idris2-unit: idris2 not found; absence is not a pass" >&2; exit 2; }

ptb_ok UT-idris2-install-proven idris2 --install proven.ipkg
ptb_ok UT-idris2-build-property-suite idris2 --build tests.ipkg
out=$(build/tests/exec/proven_tests 2>&1); rc=$?
ptb_eq UT-idris2-property-suite-exit 0 "$rc"
case $out in *"All 29 modules ran."*) ran=yes ;; *) ran=no ;; esac
ptb_eq UT-idris2-property-suite-ran-to-end yes "$ran"

# Negative control: an Idris executable that fails must be reported as a failure.
work=$(mktemp -d); trap 'rm -rf -- "$work"' EXIT
printf 'module Main\nimport System\nmain : IO ()\nmain = exitFailure\n' > "$work/Main.idr"
if (cd "$work" && idris2 Main.idr -o fails >/dev/null 2>&1); then
  ptb_fails UT-idris2-negative-control-failing-executable "$work/build/exec/fails"
else
  ptb_eq UT-idris2-negative-control-built yes no   # the control itself must build
fi
ptb_done

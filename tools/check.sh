#!/usr/bin/env bash
# Runs every check in the verification loop. `make check` calls this.
set -euo pipefail
cd "$(dirname "$0")/.."

step() { printf '\n== %s\n' "$1"; }

step "phony export"
VOXMACS_EXPORTED_VOCABULARY=$(mktemp --suffix=.json)
VOXMACS_EMACS_GRAMMARS=$(mktemp --suffix=.json)
incant_out=$(mktemp) voxmacs_out=$(mktemp) tome_out=$(mktemp)
trap 'rm -f "$VOXMACS_EXPORTED_VOCABULARY" "$VOXMACS_EMACS_GRAMMARS" "$incant_out" "$voxmacs_out" "$tome_out"' EXIT
export VOXMACS_EXPORTED_VOCABULARY VOXMACS_EMACS_GRAMMARS
tome/tools/phony-export.sh "$VOXMACS_EXPORTED_VOCABULARY"
tome/tools/emacs-grammars.sh "$VOXMACS_EMACS_GRAMMARS"

# Go and ERT are light and independent, so they run together; each
# prints when both are done. Go also checks Tome's words, sets and
# export, which it skips when Tome is not beside it. The ERT suites run
# one after the other, since each builds incant/dist and fetches deps.
incant/tools/check.sh >"$incant_out" 2>&1 & incant_pid=$!
(v=0; voxmacs/tools/check.sh >"$voxmacs_out" 2>&1 || v=1; tome/tools/check.sh >"$tome_out" 2>&1 || v=1; exit $v) & ert_pid=$!
status=0
wait $incant_pid || status=1
wait $ert_pid || status=1
step "Incant: go vet / go test"; cat "$incant_out"
step "voxmacs: ERT"; cat "$voxmacs_out"
step "Tome: ERT"; cat "$tome_out"
[ $status -eq 0 ] || exit 1

step "recognizer regression"
incant/tools/regression.sh

step "end to end"
incant/tools/e2e/run.sh

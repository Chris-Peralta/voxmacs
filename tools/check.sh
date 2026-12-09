#!/usr/bin/env bash
# Runs every check in the verification loop. `make check` calls this.
set -euo pipefail
cd "$(dirname "$0")/.."
EMACS=${EMACS:-emacs}

step() { printf '\n== %s\n' "$1"; }

step "phony export"
VOXMACS_EXPORTED_VOCABULARY=$(mktemp --suffix=.json)
VOXMACS_EMACS_GRAMMARS=$(mktemp --suffix=.json)
go_out=$(mktemp) ert_out=$(mktemp)
trap 'rm -f "$VOXMACS_EXPORTED_VOCABULARY" "$VOXMACS_EMACS_GRAMMARS" "$go_out" "$ert_out"' EXIT
export VOXMACS_EXPORTED_VOCABULARY VOXMACS_EMACS_GRAMMARS
tools/phony-export.sh "$VOXMACS_EXPORTED_VOCABULARY"
tools/emacs-grammars.sh "$VOXMACS_EMACS_GRAMMARS"

# Go and ERT are light and independent, so they run together; each
# prints when both are done.
(cd helper && go vet ./... && go test -count=1 ./...) >"$go_out" 2>&1 & go_pid=$!
(tools/ert.sh 2>&1 | grep -Ev '^   passed') >"$ert_out" & ert_pid=$!
go_status=0 ert_status=0
wait $go_pid || go_status=$?
wait $ert_pid || ert_status=$?
step "go vet / go test"
cat "$go_out"
step "ERT"
cat "$ert_out"
if [ $go_status -ne 0 ] || [ $ert_status -ne 0 ]; then exit 1; fi

step "recognizer regression"
if [ -x tools/regression.sh ]; then tools/regression.sh; else echo "not built yet"; fi

step "end to end"
if [ -x tools/e2e/run.sh ]; then tools/e2e/run.sh; else echo "not built yet"; fi

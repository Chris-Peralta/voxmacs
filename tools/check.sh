#!/usr/bin/env bash
# Runs every check in the verification loop. `make check` calls this.
set -euo pipefail
cd "$(dirname "$0")/.."
EMACS=${EMACS:-emacs}

step() { printf '\n== %s\n' "$1"; }

step "phony export"
VOXMACS_EXPORTED_VOCABULARY=$(mktemp --suffix=.json)
VOXMACS_EMACS_GRAMMARS=$(mktemp --suffix=.json)
trap 'rm -f "$VOXMACS_EXPORTED_VOCABULARY" "$VOXMACS_EMACS_GRAMMARS"' EXIT
export VOXMACS_EXPORTED_VOCABULARY VOXMACS_EMACS_GRAMMARS
tools/phony-export.sh "$VOXMACS_EXPORTED_VOCABULARY"
tools/emacs-grammars.sh "$VOXMACS_EMACS_GRAMMARS"

step "go vet / go test"
(cd helper && go vet ./... && go test -count=1 ./...)

step "ERT"
tools/ert.sh 2>&1 | grep -Ev '^   passed' 

step "recognizer regression"
if [ -x tools/regression.sh ]; then tools/regression.sh; else echo "not built yet"; fi

step "end to end"
if [ -x tools/e2e/run.sh ]; then tools/e2e/run.sh; else echo "not built yet"; fi

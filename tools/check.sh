#!/usr/bin/env bash
# Runs every check in the verification loop. `make check` calls this.
set -euo pipefail
cd "$(dirname "$0")/.."
EMACS=${EMACS:-emacs}

step() { printf '\n== %s\n' "$1"; }

step "go vet / go test"
(cd helper && go vet ./... && go test -count=1 ./...)

step "ERT"
tools/deps.sh
loads=(); for f in lisp/test/*-test.el; do loads+=(-l "$f"); done
"$EMACS" -Q -batch -L lisp -L lisp/test -L .deps/hatty.el -L .deps/cursorfree.el -L .deps/multiple-cursors.el "${loads[@]}" -f ert-run-tests-batch-and-exit 2>&1 \
  | grep -Ev '^   passed' 

step "recognizer regression"
if [ -x tools/regression.sh ]; then tools/regression.sh; else echo "not built yet"; fi

step "end to end"
if [ -x tools/e2e/run.sh ]; then tools/e2e/run.sh; else echo "not built yet"; fi

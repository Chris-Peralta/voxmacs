#!/usr/bin/env bash
# Runs the ERT suite against the pinned dependencies.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
loads=(); for f in lisp/test/*-test.el; do loads+=(-l "$f"); done
"${EMACS:-emacs}" -Q -batch -L lisp -L lisp/test -L .deps/hatty.el -L .deps/cursorfree.el -L .deps/multiple-cursors.el -L .deps/phony.el -L .deps/simulacrum.el \
  "${loads[@]}" -f ert-run-tests-batch-and-exit

#!/usr/bin/env bash
# Writes testdata/user-rules.json, what the helper hears of the user's
# phony rules in lisp/test/voxmacs-phony-test.el, which the Go tests read.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
"${EMACS:-emacs}" -Q -batch -L lisp -L lisp/test -L .deps/hatty.el -L .deps/cursorfree.el \
  -L .deps/multiple-cursors.el -L .deps/phony.el -L .deps/simulacrum.el \
  -l voxmacs-phony-test -f voxmacs-test-write-user-vocabulary 2>/dev/null

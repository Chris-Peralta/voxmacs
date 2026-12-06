#!/usr/bin/env bash
# Rewrites the docs generated from the action and command definitions.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
"${EMACS:-emacs}" -Q -batch -L lisp -L lisp/test -L .deps/hatty.el -L .deps/cursorfree.el -L .deps/multiple-cursors.el -L .deps/phony.el -L .deps/simulacrum.el \
  -l lisp/test/voxmacs-docs-test.el -f voxmacs-test-docs-write

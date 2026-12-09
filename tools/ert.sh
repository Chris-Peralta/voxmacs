#!/usr/bin/env bash
# Runs the ERT suite against the pinned dependencies.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
# Typed words are parsed by the helper.
tools/build-dist.sh
# The parser reads no Incant config of the user's.
INCANT_CONFIG_DIR=$(mktemp -d)
export INCANT_CONFIG_DIR
trap 'rm -rf "$INCANT_CONFIG_DIR"' EXIT
loads=(); for f in lisp/test/*-test.el; do loads+=(-l "$f"); done
"${EMACS:-emacs}" -Q -batch -L lisp -L lisp/test -L .deps/hatty.el -L .deps/cursorfree.el -L .deps/multiple-cursors.el -L .deps/phony.el -L .deps/simulacrum.el \
  "${loads[@]}" -f ert-run-tests-batch-and-exit

#!/usr/bin/env bash
# Writes the vocabulary file from the phony definitions in
# lisp/voxmacs-vocabulary.el: to grammar/vocabulary.json, or to $1.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
out=$(realpath -m "${1:-grammar/vocabulary.json}")
"${EMACS:-emacs}" -Q -batch -L lisp -L .deps/hatty.el -L .deps/cursorfree.el -L .deps/multiple-cursors.el \
  -L .deps/phony.el -L .deps/simulacrum.el \
  -l voxmacs-vocabulary --eval "(voxmacs-phony-write \"$out\")"
